/* f77_parse.h -- recursive-descent Fortran 77 parser, lowering straight
 * to HIR as it goes.
 *
 * One pass, syntax-directed.  F77 requires declarations to precede
 * executable statements, so nothing needs a second look, and the copied
 * backend's SSA/optimizer does the work an AST would otherwise be built
 * to enable.  Control flow is handled with an explicit stack, and
 * forward GOTO targets work because HIR blocks can be created before
 * they are filled.
 *
 * STATEMENT CLASSIFICATION is the interesting part, and it cannot be
 * done by the lexer: F77 has no reserved words, so `IF` and `DO` are
 * legal variable names.  The rules implemented in f77_classify():
 *
 *   IF( ... )   -- match the balanced parens, then look at what follows:
 *                  THEN -> block IF, `=` -> assignment to the array
 *                  element IF(...), digits -> arithmetic IF, anything
 *                  else -> logical IF.
 *   DO          -- a DO statement needs a top-level `=` AND a top-level
 *                  `,` after it.  That is the whole difference between
 *                  `DO 20 I = 1, 10` (a loop) and `DO20I = 1.10` (an
 *                  assignment to the variable DO20I).
 *   otherwise   -- a top-level `=` means assignment; if there is none,
 *                  dispatch on a keyword prefix.
 */
#ifndef F77_PARSE_H
#define F77_PARSE_H

/* SLOW-32 is 32-bit, so addresses are plain ints. */
#define HL_ADDR_TY TY_INT

/* Append a call argument (tag: hir.h h_carg_tag; 0 a plain word).  The
 * pool grows (tables.h, TAB_HIR_CARG), so every writer comes through
 * here -- as hir_lower.h's hl_carg_push for C. */
static void f77_carg(int v, int tag) {
    hir_carg_room(1);
    h_carg[h_ncarg] = v;
    h_carg_tag[h_ncarg] = tag;
    h_ncarg = h_ncarg + 1;
}

/* --- symbols -------------------------------------------------------- */

#define F77_MAX_SYM 1024
#define F77_MAX_RANK 7                 /* the F77 limit */
static char f77_sname[F77_MAX_SYM][F77_MAX_NAME];
static int  f77_sty[F77_MAX_SYM];      /* TY_INT / TY_FLOAT / TY_DOUBLE */
static int  f77_sval[F77_MAX_SYM];     /* HIR alloca */
static int  f77_srank[F77_MAX_SYM];    /* 0 = scalar */
static int  f77_slo[F77_MAX_SYM][F77_MAX_RANK];   /* lower bound per dim */
static int  f77_sext[F77_MAX_SYM][F77_MAX_RANK];  /* constant extent */
/* Adjustable dimensions: DOUBLE PRECISION A(LDA,1) inside a subprogram,
 * where LDA is itself a dummy argument.  LINPACK is built on this.  When
 * f77_sextv[s][k] >= 0 the extent is that HIR value (computed in the
 * declaration part) and f77_sext[s][k] is meaningless. */
static int  f77_sextsym[F77_MAX_SYM][F77_MAX_RANK];   /* now: HIR value of the extent, or -1 */
static int  f77_slov[F77_MAX_SYM][F77_MAX_RANK];      /* HIR value of the lower bound, or -1 */
#define f77_sextv f77_sextsym
/* An assumed-size dummy, A(*) or A(N,*): its size is not known anywhere
 * (the * is recorded as an extent of 1). */
static int  f77_sassz[F77_MAX_SYM];
/* An automatic array (Fortran 90): a local whose bounds are not
 * constant, REAL W(MAX(M,N)) -- storage allocated when the declarations
 * close (f77_layout_static), freed at RETURN.  It had been taken for an
 * adjustable dummy's shape on a slot of one element, and LAPACK's
 * DTRSYL3 wrote its norms over the frame. */
static int  f77_sauto[F77_MAX_SYM];
static int f77_adjustable(int s) {
    int k;
    for (k = 0; k < f77_srank[s]; k++)
        if (f77_sextv[s][k] >= 0 || f77_slov[s][k] >= 0) return 1;
    return 0;
}
static int  f77_nsym;
/* fort370: NAMELIST groups of the unit (fort370 issue 4): a group's
 * name and its items' symbols, f77_nml_isym[first..first+count).  Reset
 * with the symbols at each unit (f77.c). */
#define F77_MAX_NML 64
#define F77_MAX_NMLITEM 512
static char f77_nml_gname[F77_MAX_NML][32];
static int  f77_nml_gfirst[F77_MAX_NML];
static int  f77_nml_gcount[F77_MAX_NML];
static int  f77_nml_isym[F77_MAX_NMLITEM];
static int  f77_nnml, f77_nnmlitem;
static int  f77_io_nml;        /* the group of the READ or WRITE in hand */
static int f77_nml_find(char *nm) {
    int g;
    for (g = 0; g < f77_nnml; g++) if (strcmp(f77_nml_gname[g], nm) == 0) return g;
    return -1;
}

/* Lookups start here, not at 0.  Inlining a subprogram pushes a fresh
 * scope so the callee's locals cannot resolve to identically-named
 * caller locals -- without this, a callee's `I` would silently become
 * the caller's `I`. */
static int  f77_scope_base;
static int  f77_label_base;

/* Is `s` a dummy argument?  Dummy arguments are passed BY REFERENCE in
 * Fortran, so the symbol's value is already an address and there is no
 * alloca behind it -- everything downstream works off an address, so
 * loads, stores and subscripting need no special case. */
static int  f77_sarg[F77_MAX_SYM];

/* Hi-word slot for a scalar DOUBLE local, or -1.
 *
 * A double is an 8-byte alloca whose hi word is normally reached with
 * `ADDI base,4` at each use.  That ADDI is a use of the alloca which is
 * neither a LOAD nor a STORE, and every mem2reg scan reads such a use
 * as address-taken -- so NO double was ever promoted to a register, and
 * every one lived in memory.  A routine with one double and one integer
 * emitted twelve frame accesses.
 *
 * Giving the hi word its OWN alloca, emitted beside the lo one, means
 * neither slot ever has its address taken: each has only direct word
 * LOAD/STOREs, which is exactly what the promoter accepts.  The hi slot
 * keeps the frame offset the ADDI would have addressed, so the layout
 * is unchanged. */
static int  f77_shi[F77_MAX_SYM];
static int  f77_split_count;
static int  f77_split_on = -1;

/* Static storage flags: member of a COMMON block / named in SAVE. */
static int  f77_scom[F77_MAX_SYM];
static int  f77_ssaved[F77_MAX_SYM];

/* Read-only dummy-load tracking, for LICM's h_ld_ro assertion.  F77
 * 15.9.3.6: while a subprogram executes, its scalar dummies cannot
 * legally be modified through any other name -- so a load of one is
 * loop-invariant even across stores and calls, UNLESS this unit
 * itself stores to it (assignment, DO variable, READ target, or its
 * address passed onward).  One-pass compilation means the store may
 * be seen after the load, so loads are recorded and the flag is
 * RETRACTED at unit end for every symbol that got stored. */
static int  f77_sopt[F77_MAX_SYM];       /* an OPTIONAL dummy argument */
/* POINTER (Fortran 90 5.1.2.4): a scalar's slot holds its target's address,
 * read at each reference (f77_ptr_deref); an array's is a descriptor --
 * base, (extent, stride) per dimension as an assumed-shape array's, then
 * the lower bounds -- read at each use, the symbol f77_sashape too.
 * TARGET: what a pointer may point to. */
static int  f77_sptr[F77_MAX_SYM];
static int  f77_starg[F77_MAX_SYM];
static int  f77_sparr[F77_MAX_SYM];      /* a PARAMETER array: static, read-only; its values from f77_sparr_at (-1: not here) */
static int  f77_sparr_at[F77_MAX_SYM];
static int  f77_sparr_cnt[F77_MAX_SYM];  /* a structure PARAMETER's: how many component values */
static int  f77_scalc[F77_MAX_SYM];      /* an ALLOCATABLE component's temporary (f77_sptr too: its descriptor) */
static int  f77_sintout[F77_MAX_SYM];    /* a dummy said INTENT(OUT) */
static int  f77_sdeclared[F77_MAX_SYM];  /* a type statement of this unit has named it */
static int  f77_sassoc[F77_MAX_SYM];     /* a module's entity here by host association (1) or USE (2) */
/* Host association of variables (Fortran 90).  A host of internal
 * procedures has, before it is compiled, the names its procedures' text
 * uses (f77_hc_name, f77.c's f77_host_cands); a local of it among them is
 * made static (f77_shost 1), its procedures binding the storage by name,
 * and a dummy, or anything whose address or extents are the call's, goes
 * through a table in its frame (f77_shost 2), whose address its internal
 * procedures take as a hidden last argument and pass on to each other
 * (f77_htab). */
#define F77_MAX_HC 2048
static char f77_hc_name[F77_MAX_HC][F77_MAX_NAME];
static int  f77_hc_n;
static int  f77_hc_host = -1;
static int  f77_shost[F77_MAX_SYM];
static int  f77_htab = -1;
static void f77_host_late(int t);
static int  f77_hc_has(char *nm) {
    int k;
    for (k = 0; k < f77_hc_n; k++) if (strcmp(f77_hc_name[k], nm) == 0) return 1;
    return 0;
}
static int  f77_sstored[F77_MAX_SYM];
#define F77_MAX_LDRO 4096
static int  f77_ldro_inst[F77_MAX_LDRO];
static int  f77_ldro_sym[F77_MAX_LDRO];
static int  f77_ldro_n;

static void f77_ldro_note(int inst, int s) {
    if (inst < 0 || f77_ldro_n >= F77_MAX_LDRO) return;
    h_ld_ro[inst] = 1;
    f77_ldro_inst[f77_ldro_n] = inst;
    f77_ldro_sym[f77_ldro_n] = s;
    f77_ldro_n = f77_ldro_n + 1;
}

static int f77_unit_entries;    /* the unit being compiled is or has an ENTRY (set by hl_func) */
static int f77_ldro_local_ok(int s);
static void f77_ldro_finalize(void) {
    int i;
    for (i = 0; i < f77_ldro_n; i++) {
        if (f77_sstored[f77_ldro_sym[i]] || f77_sopt[f77_ldro_sym[i]] || f77_sassoc[f77_ldro_sym[i]] ||
            (!f77_sarg[f77_ldro_sym[i]] && !f77_ldro_local_ok(f77_ldro_sym[i])))
            h_ld_ro[f77_ldro_inst[i]] = 0;
    }
}
static int  f77_sgidx[F77_MAX_SYM];    /* ps_g* index once bound static */
static int  f77_sgoff[F77_MAX_SYM];    /* byte offset inside that object */

/* --- CHARACTER ---------------------------------------------------------
 *
 * A CHARACTER*n entity is n bytes of storage and nothing else: no
 * descriptor, no terminator.  A character-valued EXPRESSION is an
 * ADDRESS (the HIR value f77_primary returns) plus a LENGTH, carried
 * beside ex_ty in ex_len (an HIR int value) and ex_clen (the constant
 * when it is known at compile time, else -1).  Lengths are constant
 * everywhere except an assumed-length dummy, CHARACTER*(*), whose
 * length arrives as a hidden INTEGER argument appended after the
 * regular ones -- one per CHARACTER actual, in order, the gfortran
 * convention -- and a CHARACTER FUNCTION, which takes its result
 * buffer and length as two hidden leading arguments. */
static int  f77_slen[F77_MAX_SYM];     /* length in bytes, -1 = assumed (*) */
static int  f77_slenv[F77_MAX_SYM];    /* HIR value of the length when -1 */
static unsigned char f77_slenx[F77_MAX_SYM];  /* ... a length it declares (F77_LEN_RT), not a hidden one */
static int  f77_spstr[F77_MAX_SYM];    /* CHARACTER PARAMETER: string index */
static int  f77_sexternal[F77_MAX_SYM]; /* named in EXTERNAL */
static char *f77_slink[F77_MAX_SYM];     /* a USEd module procedure's link name, or NULL */
static int  f77_sme[F77_MAX_SYM];        /* ... its module entity (a procedure, a generic), or -1 */
static int  f77_sintrinsic[F77_MAX_SYM]; /* named in INTRINSIC */
/* ALLOCATABLE (Fortran 90): the symbol's slot is a descriptor, 4 + 8*rank
 * bytes -- the storage's address, then per dimension its lower bound and
 * extent -- and every element address and bound is loaded from it.  It is
 * reached only by an ADDI of the slot (f77_desc_at), which the guard holds
 * it to. */
static int  f77_salloc[F77_MAX_SYM];
/* An assumed-shape dummy (Fortran 90): A(:), A(lo:,:) ...  Its value is
 * a descriptor the caller built -- the base address, then per dimension
 * the extent and the stride in elements -- and its lower bounds are the
 * declaration's (f77_slo).  Never inlined (the scan marks the unit). */
static int  f77_sashape[F77_MAX_SYM];
/* A hidden array (f77_hidden_array): an array-valued intrinsic's result,
 * a constructor's values, an evaluated array expression -- assumed-shape
 * in form, its descriptor built by the compiler, its name put in the text
 * in place of what it holds.  f77_shcount: its number of elements when
 * known at compile time (RESHAPE's SHAPE needs that), else -1. */
static int  f77_shidden[F77_MAX_SYM];
static int  f77_shcount[F77_MAX_SYM];
static int  f77_shext[F77_MAX_SYM][F77_MAX_RANK];  /* a hidden array's extents where constant, else -1 */
/* LOGICAL shares TY_INT with INTEGER in the backend; what tells them
 * apart for list-directed output (T/F vs a number) is this flag on the
 * symbol, carried through expressions in ex_log. */
static int  f77_slog[F77_MAX_SYM];
/* fort370: the storage of an INTEGER*2 (2) or LOGICAL*1 (1) item --
 * its value is TY_INT, as FORTRAN H computes in fullword registers, but
 * it is loaded and stored at this width (fort370 issue 10); 0 for a
 * fullword or any other type. */
static signed char f77_snar[F77_MAX_SYM];
static int f77_sdt[F77_MAX_SYM];           /* TY_DERIVED: its type, an index of f77_dt_* */
static int  f77_imp_log[26];
static int  f77_imp_nar[26];          /* IMPLICIT INTEGER*2, LOGICAL*1 per letter */
static int  ex_log;
static int  f77_decl_log;              /* the type statement being parsed is LOGICAL */
static int  f77_imp_len[26];           /* IMPLICIT CHARACTER*n per letter */
static int  ex_len;
static int  ex_clen;
static int  f77_act_len;               /* length of the last f77_actual_addr, or -1 */
static int  f77_act_ty;                /* ... its type (f77_gty), +16 for a whole array, -1 a procedure (generic resolution) */
static int  f77_act_dt;                /* ... a structure's derived type, else -1 */
static int *f77_gp_dts;                /* the actuals' derived types, for f77_generic_pick; NULL none */

/* The unit's dummies in order (also the copy-in list), the count of
 * its incoming words, and the length of the last CHARACTER READ
 * target; declared here because the static layout reads them. */
#define F77_MAX_COPYIN 32
static int f77_ci_sym[F77_MAX_COPYIN];   /* the dummy's symbol */
static int f77_ci_addr[F77_MAX_COPYIN];  /* its original address value */
static int f77_ci_n;
static int f77_unit_nparams;
static int f77_rd_len;
static int f77_inline_depth;

/* What Fortran 95 deleted (its Annex B.1) is compiled as before, and in
 * free form said: a fixed-form file may be FORTRAN 77, where each of
 * them is the standard's own and FCVS asks for it. */
static void f77_deleted(char *what) {
    char m[128];
    if (!lx_free) return;
    strcpy(m, what);
    strcat(m, " is a feature Fortran 95 deleted");
    f77_warn(m);
}
static int f77_reduce(int in);
static int f77_merge(void);
static int f77_arr_inquiry(int in);
/* The array-expression context (Fortran 90): while the right side of an
 * array assignment is parsed, inside the loops over its shape, f77_aex_k
 * is the shape's rank and f77_aex_cnt[j] the j-th loop's iteration count
 * (from 0); an array operand there -- a section or a whole array -- is
 * the element those counts reach (f77_aex_elem).  0 elsewhere. */
static int f77_aex_k;
/* WHERE (Fortran 90): the mask, evaluated once into a heap temporary of
 * its shape (INTEGERs, in array element order): 1 where the assignments
 * of the part being compiled are made (the control mask of Fortran 95's
 * 7.5.3.2), 2 where an ELSEWHERE's may yet be (the pending mask), 0 where
 * neither.  f77_where_want is which of them the assignments are for: 1,
 * and 2 after the ELSEWHERE with no mask.  Active for the array
 * assignments of the text the WHERE is in, not a spliced callee's
 * (f77_where_depth).  -1: none.  A WHERE inside one (Fortran 95) has a
 * temporary of its own, and the outer's waits on f77_where_stk. */
#define F77_MAX_WHERE 16
static int f77_where_tmp = -1;
static int f77_where_want;
static int f77_where_depth;
static int f77_where_nt;
static int f77_where_ext[8];
static int f77_where_sp;
static int f77_where_stk[F77_MAX_WHERE][4 + 8];
static int f77_aex_cnt[8];
static int f77_aex_first(int from, int to, int *at);
static int f77_match_paren(int i);
static int f77_aex_ext[8];          /* the loops' extents (HIR values), for the conformance check */
static int f77_aex_elem(int s, int whole);
/* Entering the loops of an array expression of rank nt, counts cnt[] and
 * extents ext[], and leaving them: the context saved and restored, as a
 * consumer's loops may sit inside another's (a reduction in an assignment). */
typedef struct { int k; int cnt[8]; int ext[8]; } F77AexSave;
static void f77_aex_enter(F77AexSave *sv, int nt, int *cnt, int *ext) {
    int j;
    sv->k = f77_aex_k;
    for (j = 0; j < 8; j++) { sv->cnt[j] = f77_aex_cnt[j]; sv->ext[j] = f77_aex_ext[j]; }
    f77_aex_k = nt;
    for (j = 0; j < nt && j < 8; j++) { f77_aex_cnt[j] = cnt[j]; f77_aex_ext[j] = ext[j]; }
}
static void f77_aex_leave(F77AexSave *sv) {
    int j;
    f77_aex_k = sv->k;
    for (j = 0; j < 8; j++) { f77_aex_cnt[j] = sv->cnt[j]; f77_aex_ext[j] = sv->ext[j]; }
}
static int f77_result_sym;          /* FUNCTION: its result variable (f77_bind_unit) */
/* An array-valued FUNCTION (Fortran 90).  Its result is a local array of
 * the declared shape; at each return it is copied to the heap and the
 * caller's descriptor, hidden argument 0, filled in (f77_afn_copyout): base,
 * then (extent, stride) per dimension, a hidden array's.  The caller frees
 * the copy with its statement's temporaries (f77_av_eval, AV_UFUNC). */
static int f77_result_desc = -1;    /* the callee's: the descriptor's address */
static int f77_afn_desc = -1;       /* the caller's: the descriptor the next such call fills */
static int f77_afn_rank;            /* ... and the rank the call found */
static int f77_afn_len;             /* ... and a CHARACTER result's length */
static void f77_assign_params(int n);

/* COMPLEX: a parser-level type id (never the type of an HIR
 * instruction).  A COMPLEX value is two REAL words, re in the value and
 * im in ex_hi -- the channel DOUBLE PRECISION already uses for its hi
 * word -- so every pair site (split frame slots, load/store, return in
 * r1/r2, CALLHI) carries it with a type test added. */
#define TY_CPLX 9
/* COMPLEX*16 (DOUBLE COMPLEX): two DOUBLE PRECISION parts, real then
 * imaginary, 16 bytes.  A double is already two words here, so a
 * COMPLEX*16 value does not ride the value/ex_hi pair as COMPLEX does: in
 * an expression it is the ADDRESS of its 16 bytes (an HL_ADDR_TY value).
 * A variable or element reference yields its own address; every
 * operation reads its operands' parts and writes a fresh frame temporary
 * (f77_dcx_make), so nothing writes the bytes a pending value points at,
 * and an assignment copies.  docs/plans/fortran77.md "COMPLEX*16".  Never
 * the type of an HIR instruction: f77_dcx_guard stops a unit in which one
 * is, a value having reached code that does not handle the type. */
#define TY_DCPLX 10
/* A derived type (Fortran 90): a value of one is its address, as a
 * COMPLEX*16's is, and the guard holds it to that (f77_dcx_mark); the
 * type is f77_sdt (a symbol's), ex_dt (an expression's). */
#define TY_DERIVED 11
/* A hexadecimal or octal constant of DATA (MIL-STD-1753 Z'1F', O'17'),
 * only ever the type of a DATA value: its bits are in f77_cx_u. */
#define TY_HEXC 11

/* fort370: the storage width of a length on INTEGER or LOGICAL --
 * INTEGER*2 a halfword, LOGICAL*1 a byte, as FORTRAN H has them (issue
 * 10); 0 for a fullword, INTEGER*4 and LOGICAL*4 among them. */
static int f77_lennar(int ty, int n, int lg) {
    if (ty != TY_INT) return 0;
    if (lg) return n == 1 ? 1 : 0;
    return n == 2 ? 2 : 0;
}

/* Element size: a CHARACTER element is its length. */
/* Derived types (Fortran 90 4.4): each a layout the front end computes,
 * its components offsets in it.  f77_dt_*: per type; f77_dc_*: per
 * component, a type's f77_dt_nc of them from f77_dt_c0. */
#define F77_MAX_DT  256
#define F77_MAX_DTC 4096
static char f77_dt_name[F77_MAX_DT][F77_MAX_NAME];
static char f77_dt_mod[F77_MAX_DT][F77_MAX_NAME];   /* its module, for its identity across files; "" a unit's */
static int  f77_dt_size[F77_MAX_DT];
static int  f77_dt_align[F77_MAX_DT];
static int  f77_dt_c0[F77_MAX_DT];
static int  f77_dt_nc[F77_MAX_DT];
static int  f77_dt_seq[F77_MAX_DT];                 /* 1: SEQUENCE; 2: its components PRIVATE */
static int  f77_dt_unit[F77_MAX_DT];                /* the unit that defined it, -1 if read */
static int f77_seq_ok(int s, char *what);
/* Default initialization (Fortran 95 4.4.1): the bytes a structure of the
 * type starts with -- its components' = value and => NULL(), zero where
 * none says -- or NULL for a type without; and the name of the static
 * copy the compiled program fills from, made when first wanted. */
static unsigned char *f77_dt_dfl[F77_MAX_DT];
static char *f77_dt_dflg[F77_MAX_DT];
static int  f77_ndt;
static char f77_dc_name[F77_MAX_DTC][F77_MAX_NAME];
static int  f77_dc_ty[F77_MAX_DTC];
static int  f77_dc_log[F77_MAX_DTC];
static int  f77_dc_nar[F77_MAX_DTC];
static int  f77_dc_len[F77_MAX_DTC];
static int  f77_dc_dt[F77_MAX_DTC];
static int  f77_dc_rank[F77_MAX_DTC];
static int  f77_dc_lo[F77_MAX_DTC][7];
static int  f77_dc_ext[F77_MAX_DTC][7];
static int  f77_dc_off[F77_MAX_DTC];
static int  f77_dc_ptr[F77_MAX_DTC];                /* 1 a POINTER component: a slot, or a descriptor; 2 an ALLOCATABLE one, a descriptor */
static int  f77_ndc;
/* the types the unit being compiled sees, by name: its own, its host's,
 * its modules' -- each by the name it has here, which a USE may have
 * given it (USE M, POINT => PT) */
static int  f77_dtv[F77_MAX_DT];
static char f77_dtv_name[F77_MAX_DT][F77_MAX_NAME];
static int  f77_ndtv;
static int  f77_dt_find(char *nm) {
    int k;
    for (k = f77_ndtv - 1; k >= 0; k--) if (strcmp(f77_dtv_name[k], nm) == 0) return f77_dtv[k];
    return -1;
}
/* The type of name nm defined in module mod ("" a unit's), or -1. */
static int f77_dt_lookup(char *nm, char *mod) {
    int k;
    for (k = 0; k < f77_ndt; k++) if (strcmp(f77_dt_name[k], nm) == 0 && strcmp(f77_dt_mod[k], mod) == 0) return k;
    return -1;
}
/* Is type b type a, or the type of one of its components' (deep)? */
static int f77_dt_reaches(int a, int b) {
    int c;
    if (a == b) return 1;
    for (c = f77_dt_c0[a]; c < f77_dt_c0[a] + f77_dt_nc[a]; c++)
        if (f77_dc_dt[c] >= 0 && f77_dc_dt[c] != a && f77_dt_reaches(f77_dc_dt[c], b)) return 1;
    return 0;
}
static void f77_dt_see_as(int dt, char *nm) {
    int k;
    for (k = 0; k < f77_ndtv; k++) if (f77_dtv[k] == dt && strcmp(f77_dtv_name[k], nm) == 0) return;
    if (f77_ndtv < F77_MAX_DT) { f77_dtv[f77_ndtv] = dt; strcpy(f77_dtv_name[f77_ndtv], nm); f77_ndtv = f77_ndtv + 1; }
}
static void f77_dt_see(int dt) { f77_dt_see_as(dt, f77_dt_name[dt]); }
static int  ex_dt = -1;                            /* a TY_DERIVED expression's type */
static int  f77_dt_fresh = -1;                     /* a derived FUNCTION's result just made (f77_dt_fcall) */
static void f77_dt_assign(int addr, int v, int dt);
/* Results of derived FUNCTIONs with ALLOCATABLE components, made and not
 * yet consumed: a call that takes one as an actual frees its components
 * after it returns (f77_dtf_after); an assignment takes them over. */
static int f77_dtf_v[64]; static int f77_dtf_dt[64]; static int f77_dtf_n;
static int f77_dtp_v[64]; static int f77_dtp_dt[64]; static int f77_dtp_n;   /* consumed: freed at the statement's end */
static void f77_dtf_after(int r);
static void f77_dtf_flush(void);
/* The ALLOCATABLE components of a structure of type dt at byte off0,
 * nested in its (non-POINTER) structure components too, flattened: each
 * one's descriptor's offset, rank and element size.  Their count, or -1
 * when more than max. */
#define F77_MAX_DTA 64
static int f77_dta_list(int dt, int off0, int *offs, int *rk, int *esz, int max) {
    int c; int n;
    n = 0;
    if (dt < 0) return 0;               /* a type an earlier error left unknown */
    for (c = f77_dt_c0[dt]; c < f77_dt_c0[dt] + f77_dt_nc[dt]; c++) {
        if (f77_dc_ptr[c] == 2) {
            int e;
            if (n >= max) return -1;
            e = f77_dc_ty[c] == TY_CHAR ? f77_dc_len[c] : f77_dc_ty[c] == 11 ? f77_dt_size[f77_dc_dt[c]] :
                f77_dc_nar[c] ? f77_dc_nar[c] : f77_dc_ty[c] == TY_CPLX ? 8 : f77_dc_ty[c] == TY_DCPLX ? 16 : ty_size(f77_dc_ty[c]);
            offs[n] = off0 + f77_dc_off[c]; rk[n] = f77_dc_rank[c]; esz[n] = e;
            n = n + 1;
        } else if (f77_dc_ptr[c] == 0 && f77_dc_ty[c] == 11) {        /* TY_DERIVED */
            int ne; int k; int q;
            ne = 1;
            for (k = 0; k < f77_dc_rank[c]; k++) ne = ne * f77_dc_ext[c][k];
            for (q = 0; q < ne; q++) {
                int m;
                m = f77_dta_list(f77_dc_dt[c], off0 + f77_dc_off[c] + q * f77_dt_size[f77_dc_dt[c]], offs + n, rk + n, esz + n, max - n);
                if (m < 0) return -1;
                n = n + m;
            }
        }
    }
    return n;
}
/* A constant's REAL or DOUBLE PRECISION value as an INTEGER.  Out of an
 * INTEGER's range the C conversion is undefined, and the hosts differ
 * (an ARM saturates, an x86 gives the smallest INTEGER), so a constant
 * folded here would be one program on a Mac and another on a PC: it
 * saturates, and a NaN is 0. */
static void f77_icon_fits(void) {
    if (lex_ibig && !f77_scan_mode) f77_error("an INTEGER constant too large for an INTEGER");
}
static int f77_d2i(double d) {
    if (d != d) return 0;
    if (d >= 2147483647.0) return 2147483647;
    if (d <= -2147483648.0) return -2147483647 - 1;
    return (int)d;
}

/* How many ALLOCATABLE components a structure of type dt has (-1: more
 * than this compiler follows). */
static int f77_dt_nalloc(int dt) {
    int offs[F77_MAX_DTA]; int rk[F77_MAX_DTA]; int esz[F77_MAX_DTA];
    if (dt < 0) return 0;
    return f77_dta_list(dt, 0, offs, rk, esz, F77_MAX_DTA);
}
static int f77_desig_follows(void);
static int f77_dt_desig(int s);
static int f77_ptr_deref(int s);
static int f77_dt_value(int s);
static int f77_dt_construct(int dt);
static void f77_io_derived(int addr, int dt);
static int f77_td_in;
static int f77_td_base; static int f77_td_scope;
static int f77_td_stmt(int cls);
static int f77_is_typedef(void);
static void f77_td_begin(void);
static int f77_dtt_used;
static int f77_dtt_n;
static int f77_rd_dt;           /* a structure READ item's type */
static void f77_copy_n(int dst, int src, int n);

static int f77_esize(int s) {
    if (f77_sty[s] == 11 && f77_sdt[s] >= 0) return f77_dt_size[f77_sdt[s]];     /* TY_DERIVED */
    if (f77_snar[s]) return f77_snar[s];
    if (f77_sty[s] == TY_CHAR) return f77_slen[s] > 0 ? f77_slen[s] : 1;
    if (f77_sty[s] == TY_CPLX) return 8;
    if (f77_sty[s] == TY_DCPLX) return 16;
    return ty_size(f77_sty[s]);
}
static int f77_tysize(int ty) { return ty == TY_CPLX ? 8 : ty == TY_DCPLX ? 16 : ty_size(ty); }
/* The HIR type of a variable's storage slot: a COMPLEX is two REAL words,
 * a COMPLEX*16 four words reached by address (never promoted). */
static int f77_aty(int ty) { return ty == TY_CPLX ? TY_FLOAT : ty == TY_DCPLX ? TY_INT : ty; }

/* A length after a type, *n (an extension, as fort370 reads it): REAL*8
 * is DOUBLE PRECISION and REAL*4 takes it back, COMPLEX*16 is DOUBLE
 * COMPLEX and COMPLEX*8 takes it back, INTEGER*2 and LOGICAL*1 are
 * narrow (f77_lennar) and INTEGER*4 and LOGICAL*4 the types themselves.
 * Any other length is refused when `say`: INTEGER*8 and REAL*16 were
 * taken without a word as INTEGER and REAL. */
static int f77_lenty(int ty, int n, int lg, int say) {
    int ok;
    if (ty == TY_INT) ok = n == 4 || n == (lg ? 1 : 2);
    else if (ty == TY_FLOAT || ty == TY_DOUBLE) ok = n == 4 || n == 8;
    else if (ty == TY_CPLX || ty == TY_DCPLX) ok = n == 8 || n == 16;
    else ok = 1;
    if (!ok) {
        if (say) {
            char m[80];
            sprintf(m, "%s*%d is not supported",
                    ty == TY_INT ? (lg ? "LOGICAL" : "INTEGER") : ty == TY_FLOAT || ty == TY_DOUBLE ? "REAL" : "COMPLEX", n);
            f77_error(m);
        }
        return ty;
    }
    if (ty == TY_FLOAT || ty == TY_DOUBLE) return n == 8 ? TY_DOUBLE : TY_FLOAT;
    if (ty == TY_CPLX || ty == TY_DCPLX) return n == 16 ? TY_DCPLX : TY_CPLX;
    return ty;
}
static int f77_ispair(int ty) { return ty == TY_DOUBLE || ty == TY_CPLX; }

/* --- EQUIVALENCE -------------------------------------------------------
 *
 * Each statement's groups are flattened into pairs: addr(a)+oa ==
 * addr(b)+ob, with the offsets in bytes from constant subscripts (and,
 * later, substrings).  Layout resolves them at the close of the
 * declaration part with a union-find that carries offsets, then either
 * hangs the group on the COMMON block one of its members belongs to or
 * gives it a static object of its own -- storage association means
 * static storage, the same trade SAVE makes. */
#define F77_MAX_EQ 256
static int f77_eq_sa[F77_MAX_EQ];
static int f77_eq_oa[F77_MAX_EQ];
static int f77_eq_sb[F77_MAX_EQ];
static int f77_eq_ob[F77_MAX_EQ];
static int f77_eq_n;
static int f77_eq_parent[F77_MAX_SYM];   /* union-find; -1 = not involved */
static int f77_eq_delta[F77_MAX_SYM];    /* addr(s) = addr(parent) + delta */

/* PARAMETER named constants: no storage, value folded at parse time.
 * The value is kept in both domains and converted per the symbol's
 * type at each use. */
static int    f77_sparam[F77_MAX_SYM];
static int    f77_spival[F77_MAX_SYM];
static double f77_spdval[F77_MAX_SYM];
static double f77_spdval2[F77_MAX_SYM];  /* COMPLEX PARAMETER: imaginary part */

/* Explicitly typed by a type declaration (or a typed FUNCTION
 * header): what IMPLICIT NONE checks, and what an IMPLICIT statement
 * must not retype. */
static int    f77_styped[F77_MAX_SYM];

/* Per-unit implicit typing map, letter -> type.  bind_unit resets it
 * to the default rule (I-N INTEGER, the rest REAL) and the IMPLICIT
 * statement rewrites ranges; before the first bind (the phase-1 unit
 * scan) the default rule applies directly. */
static int f77_imp_map[26];
static int f77_imp_ready;
static int f77_imp_none;       /* the letters IMPLICIT NONE leaves untyped, a bit each (A = bit 0) */
static int f77_imp_said;       /* this unit's IMPLICIT statements: 1 NONE, 2 a typed one */
static int f77_imp_set;        /* the letters its IMPLICIT statements gave a type, a bit each */
static int f77_imp_late;       /* a specification IMPLICIT may not follow has been seen */
static int f77_ib_in;          /* in an interface body (f77_ib_begin) */
#define F77_IMP_ALL ((1 << 26) - 1)
/* Is a name with nm's first letter left untyped by IMPLICIT NONE?  A
 * contained procedure's own IMPLICIT gives back the letters it names
 * (F90 5.3), the host's NONE holding for the rest. */
static int f77_imp_none_for(const char *nm) {
    return nm[0] >= 'A' && nm[0] <= 'Z' && ((f77_imp_none >> (nm[0] - 'A')) & 1);
}

/* Defined (tentatively) again beside their own logic further down. */
static int f77_decls_open;

static int f77_implicit_ty(char *nm) {
    int c;
    c = nm[0];
    if (f77_imp_ready && c >= 'A' && c <= 'Z') return f77_imp_map[c - 'A'];
    if (c >= 'I' && c <= 'N') return TY_INT;
    return TY_FLOAT;
}

static int f77_frame;   /* bytes of locals allocated so far */

/* --- statement functions ---------------------------------------------
 *
 * NAME(d1, d2, ...) = expr in the declaration part.  The definition is
 * kept as TEXT (with its blank-boundary flags), and every reference
 * re-lexes it: the actuals are evaluated into fresh temporaries, each
 * dummy name is bound to its temporary for the duration (f77_sym
 * consults the bindings first), and the expression is parsed in place
 * with the scanner pointed at the saved text -- the same checkpoint and
 * restore the inliner uses, minus the scope push, because every other
 * name in the expression must still resolve to the unit's variables. */
#define F77_MAX_STF      64
#define F77_MAX_STF_ARGS 16
#define F77_STF_POOL     16384
static int  f77_stf_sym[F77_MAX_STF];
static int  f77_stf_nargs[F77_MAX_STF];
static char f77_stf_arg[F77_MAX_STF][F77_MAX_STF_ARGS][F77_MAX_NAME];
static int  f77_stf_argty[F77_MAX_STF][F77_MAX_STF_ARGS];
static int  f77_stf_arglen[F77_MAX_STF][F77_MAX_STF_ARGS];   /* a CHARACTER dummy's length */
static int  f77_stf_arglog[F77_MAX_STF][F77_MAX_STF_ARGS];   /* a LOGICAL dummy */
static int  f77_stf_text[F77_MAX_STF];
static int  f77_stf_len[F77_MAX_STF];
static int  f77_stf_n;
static char f77_stf_pool[F77_STF_POOL];
static unsigned char f77_stf_pbrk[F77_STF_POOL];
static int  f77_stf_pool_n;
#define F77_MAX_STFB 64
static char f77_stfb_name[F77_MAX_STFB][F77_MAX_NAME];
static int  f77_stfb_sym[F77_MAX_STFB];
static int  f77_stfb_n;

/* Names whose ADDRESS leaves the unit -- READ list items and actual
 * arguments -- collected per unit in phase 1 (over-approximated from
 * the text: any identifier standing alone inside the parentheses that
 * follow an identifier).  A DOUBLE PRECISION or COMPLEX scalar on this
 * list keeps its two words in ONE frame slot: the split lo/hi slots
 * are promotable only while nothing writes them behind the compiler's
 * back, and the dead-ADDI marker that was meant to say "address taken"
 * is removed by DCE before the next promotion pass runs -- READ into a
 * split double returned the value from before the READ. */
#define F77_MAX_ESC 8192
static int  f77_cur_unit;              /* defined with the FORMAT tables */
static char f77_esc_name[F77_MAX_ESC][F77_MAX_NAME];
static int  f77_esc_unit[F77_MAX_ESC];
static int  f77_nesc;

static void f77_esc_add(int unit, char *nm, int len) {
    int i;
    if (len <= 0 || len >= F77_MAX_NAME || f77_nesc >= F77_MAX_ESC) return;
    for (i = 0; i < f77_nesc; i++)
        if (f77_esc_unit[i] == unit && strncmp(f77_esc_name[i], nm, len) == 0 &&
            f77_esc_name[i][len] == 0) return;
    memcpy(f77_esc_name[f77_nesc], nm, len);
    f77_esc_name[f77_nesc][len] = 0;
    f77_esc_unit[f77_nesc] = unit;
    f77_nesc = f77_nesc + 1;
}

static int f77_name_escapes(int unit, char *nm) {
    int i;
    for (i = 0; i < f77_nesc; i++)
        if (f77_esc_unit[i] == unit && strcmp(f77_esc_name[i], nm) == 0) return 1;
    return 0;
}

/* Phase-1 scan of one assembled statement for escaping names. */
static void f77_esc_scan(int unit) {
    int i;
    int j;
    int k;
    int depth;
    int isread;
    /* READ list items: after the control list, or after `fmt,` */
    if (strncmp(lx_stmt, "READ", 4) == 0) {
        i = 4;
        if (i < lx_stmt_len && lx_stmt[i] == '(') {
            depth = 0;
            while (i < lx_stmt_len) {
                if (lx_stmt[i] == '(') depth = depth + 1;
                else if (lx_stmt[i] == ')') { depth = depth - 1; if (depth == 0) { i = i + 1; break; } }
                i = i + 1;
            }
        } else {
            while (i < lx_stmt_len && lx_stmt[i] != ',') i = i + 1;
            if (i < lx_stmt_len) i = i + 1;
        }
        /* items at depth 0, separated by commas */
        while (i < lx_stmt_len) {
            j = i;
            if (lx_isalpha(lx_stmt[j])) {
                while (j < lx_stmt_len && (lx_isalpha(lx_stmt[j]) || lx_isdigit(lx_stmt[j]))) j = j + 1;
                if (j >= lx_stmt_len || lx_stmt[j] == ',') f77_esc_add(unit, lx_stmt + i, j - i);
            }
            /* skip to the next top-level comma */
            depth = 0;
            while (i < lx_stmt_len) {
                if (lx_stmt[i] == '\'') { i = i + 1; while (i < lx_stmt_len && lx_stmt[i] != '\'') i = i + 1; }
                else if (lx_stmt[i] == '(') depth = depth + 1;
                else if (lx_stmt[i] == ')') depth = depth - 1;
                else if (lx_stmt[i] == ',' && depth == 0) break;
                i = i + 1;
            }
            if (i < lx_stmt_len) i = i + 1;
        }
    }
    /* NAMELIST /G/ item, item: the runtime stores through the items'
     * addresses (fort370 issue 4); the group names between slashes are
     * not variables */
    if (strncmp(lx_stmt, "NAMELIST", 8) == 0) {
        int slashes;
        slashes = 0;
        i = 8;
        while (i < lx_stmt_len) {
            if (lx_stmt[i] == '/') { slashes = slashes + 1; i = i + 1; continue; }
            if (lx_isalpha(lx_stmt[i])) {
                j = i;
                while (j < lx_stmt_len && (lx_isalpha(lx_stmt[j]) || lx_isdigit(lx_stmt[j]))) j = j + 1;
                if (slashes % 2 == 0) f77_esc_add(unit, lx_stmt + i, j - i);
                i = j;
                continue;
            }
            i = i + 1;
        }
        return;
    }
    /* IDENT( item, item ) anywhere: a call or a subscript -- an item
     * KEYWORD=name its name (Fortran 90) -- and in a READ any
     * parenthesised list, an implied DO's items being read into.  A
     * pointer assignment's target, P => name, likewise. */
    isread = strncmp(lx_stmt, "READ", 4) == 0;
    i = 0;
    while (i < lx_stmt_len) {
        if (lx_stmt[i] == '\'') { i = i + 1; while (i < lx_stmt_len && lx_stmt[i] != '\'') i = i + 1; i = i + 1; continue; }
        if (lx_stmt[i] == '=' && i + 1 < lx_stmt_len && lx_stmt[i + 1] == '>') {
            j = i + 2;
            k = j;
            while (k < lx_stmt_len && (lx_isalpha(lx_stmt[k]) || lx_isdigit(lx_stmt[k]) || lx_stmt[k] == '_')) k = k + 1;
            if (k > j && k == lx_stmt_len) f77_esc_add(unit, lx_stmt + j, k - j);
        }
        if (lx_stmt[i] == '(' && i > 0 && (isread || lx_isalpha(lx_stmt[i - 1]) || lx_isdigit(lx_stmt[i - 1]) || lx_stmt[i - 1] == '_')) {
            j = i + 1;
            for (;;) {
                k = j;
                if (k < lx_stmt_len && lx_isalpha(lx_stmt[k])) {
                    while (k < lx_stmt_len && (lx_isalpha(lx_stmt[k]) || lx_isdigit(lx_stmt[k]) || lx_stmt[k] == '_')) k = k + 1;
                    if (k + 1 < lx_stmt_len && lx_stmt[k] == '=' && lx_isalpha(lx_stmt[k + 1])) {
                        /* KEYWORD=name */
                        int k0;
                        k0 = k + 1;
                        k = k0;
                        while (k < lx_stmt_len && (lx_isalpha(lx_stmt[k]) || lx_isdigit(lx_stmt[k]) || lx_stmt[k] == '_')) k = k + 1;
                        if (k < lx_stmt_len && (lx_stmt[k] == ',' || lx_stmt[k] == ')'))
                            f77_esc_add(unit, lx_stmt + k0, k - k0);
                    } else if (k < lx_stmt_len && (lx_stmt[k] == ',' || lx_stmt[k] == ')'))
                        f77_esc_add(unit, lx_stmt + j, k - j);
                }
                /* advance to the next top-level comma or the close */
                depth = 0;
                while (j < lx_stmt_len) {
                    if (lx_stmt[j] == '\'') { j = j + 1; while (j < lx_stmt_len && lx_stmt[j] != '\'') j = j + 1; }
                    else if (lx_stmt[j] == '(') depth = depth + 1;
                    else if (lx_stmt[j] == ')') { if (depth == 0) break; depth = depth - 1; }
                    else if (lx_stmt[j] == ',' && depth == 0) break;
                    j = j + 1;
                }
                if (j >= lx_stmt_len || lx_stmt[j] == ')') break;
                j = j + 1;
            }
        }
        i = i + 1;
    }
}

/* ASSIGN labels, collected per unit in phase 1 so an assigned GOTO
 * without a label list knows its candidates. */
#define F77_MAX_ASG 256
static int f77_asg_lab[F77_MAX_ASG];
static int f77_asg_unit[F77_MAX_ASG];
static int f77_nasg;

/* A name's symbol in scope from `base`, or -1: looked up, not made. */
static int f77_sym_at(char *nm, int base) {
    int i;
    i = base;
    while (i < f77_nsym) {
        if (strcmp(f77_sname[i], nm) == 0) return i;
        i = i + 1;
    }
    return -1;
}

/* a type's name, for messages */
static char *f77_tyname(int ty, int lg) {
    if (ty == TY_INT) return lg ? "LOGICAL" : "INTEGER";
    if (ty == TY_FLOAT) return "REAL";
    if (ty == TY_DOUBLE) return "DOUBLE PRECISION";
    if (ty == TY_CPLX) return "COMPLEX";
    if (ty == TY_DCPLX) return "COMPLEX*16";
    if (ty == TY_CHAR) return "CHARACTER";
    return "untyped";
}

/* Under IMPLICIT NONE a function reference needs its name typed in the
 * referencing unit -- an external, a dummy procedure or a FUNCTION of this
 * file alike (F77 needs it of every function name; gfortran: "has no
 * IMPLICIT type").  s < 0: the name was never declared here. */
/* A host that failed to compile leaves its internal procedures no
 * table of its names (f77.c, hl_func1): they are not told that the
 * host's names are not declared, which is not so. */
static int f77_host_failed;
static int f77_noty_sym = -1;   /* f77_sym said this one is not declared */
static int f77_noty_line;
static void f77_need_type(int s, char *nm) {
    if (s >= 0 && s == f77_noty_sym && lx_stmt_line == f77_noty_line) return;
    if (f77_host_failed) return;
    if (f77_imp_none_for(nm) && (s < 0 || !f77_styped[s])) {
        static char msg[F77_MAX_NAME + 40];
        strcpy(msg, nm);
        strcat(msg, " is not declared (IMPLICIT NONE)");
        f77_error(msg);
    }
}

static int f77_is_cname(char *nm);
static void f77_host_stf_check(char *nm);
static int f77_sym(char *nm) {
    int i;
    i = f77_stfb_n;
    while (i > 0) {
        i = i - 1;
        if (strcmp(f77_stfb_name[i], nm) == 0) return f77_stfb_sym[i];
    }
    i = f77_scope_base;
    while (i < f77_nsym) {
        if (strcmp(f77_sname[i], nm) == 0) return i;
        i = i + 1;
    }
    if (f77_nsym >= F77_MAX_SYM) { f77_error("too many symbols"); return 0; }
    if (f77_inline_depth == 0 && f77_is_cname(nm)) {
        static char cmsg[F77_MAX_NAME + 40];
        strcpy(cmsg, nm);
        strcat(cmsg, " is a construct name, not a variable");
        f77_error(cmsg);
    }
    if (f77_imp_none_for(nm) && !f77_decls_open && !f77_host_failed) {
        /* A name first seen in executable code has no declaration. */
        static char msg[F77_MAX_NAME + 40];
        strcpy(msg, nm);
        strcat(msg, " is not declared (IMPLICIT NONE)");
        f77_error(msg);
        f77_noty_sym = f77_nsym;
        f77_noty_line = lx_stmt_line;
    }
    if (!f77_decls_open) f77_host_stf_check(nm);
    strcpy(f77_sname[f77_nsym], nm);
    f77_sty[f77_nsym] = f77_implicit_ty(nm);
    f77_srank[f77_nsym] = 0;
    f77_sarg[f77_nsym] = 0;
    f77_shi[f77_nsym] = -1;
    f77_scom[f77_nsym] = 0;
    f77_ssaved[f77_nsym] = 0;
    f77_sgidx[f77_nsym] = -1;
    f77_sgoff[f77_nsym] = 0;
    f77_slen[f77_nsym] = 1;
    f77_slenv[f77_nsym] = -1;
    f77_spstr[f77_nsym] = -1;
    f77_sexternal[f77_nsym] = 0;
    f77_sauto[f77_nsym] = 0;
    f77_slenx[f77_nsym] = 0;
    f77_slink[f77_nsym] = NULL;
    f77_sme[f77_nsym] = -1;
    f77_sassoc[f77_nsym] = 0;
    f77_sopt[f77_nsym] = 0;
    f77_sptr[f77_nsym] = 0;
    f77_starg[f77_nsym] = 0;
    f77_scalc[f77_nsym] = 0; f77_sintout[f77_nsym] = 0; f77_sdeclared[f77_nsym] = 0; f77_sparr[f77_nsym] = 0;
    f77_shost[f77_nsym] = 0;
    f77_sdt[f77_nsym] = -1;
    f77_salloc[f77_nsym] = 0;
    f77_sashape[f77_nsym] = 0;
    f77_shidden[f77_nsym] = 0;
    f77_sintrinsic[f77_nsym] = 0;
    f77_slog[f77_nsym] = 0;
    f77_snar[f77_nsym] = 0;
    if (f77_imp_ready && nm[0] >= 'A' && nm[0] <= 'Z') {
        if (f77_sty[f77_nsym] == TY_CHAR) f77_slen[f77_nsym] = f77_imp_len[nm[0] - 'A'];
        f77_slog[f77_nsym] = f77_imp_log[nm[0] - 'A'];
        f77_snar[f77_nsym] = f77_imp_nar[nm[0] - 'A'];
    }
    f77_sparam[f77_nsym] = 0;
    f77_styped[f77_nsym] = 0;
    f77_sstored[f77_nsym] = 0;
    { int d; d = 0; while (d < F77_MAX_RANK) { f77_sextsym[f77_nsym][d] = -1; f77_slov[f77_nsym][d] = -1; d = d + 1; } }
    /* An implicitly typed CHARACTER (IMPLICIT CHARACTER*14 (C)) has its
     * length now and gets all of it; a declaration re-issues the slot
     * anyway.  One byte here left CVCOMP*14 overlapping its
     * neighbours (FCVS FM301, test 18). */
    if (f77_sty[f77_nsym] == TY_CHAR && f77_slen[f77_nsym] > 1)
        f77_frame = f77_frame + ((f77_slen[f77_nsym] + 3) & ~3);
    else
        f77_frame = f77_frame + f77_tysize(f77_sty[f77_nsym]);
    f77_sval[f77_nsym] = hi_emit(HI_ALLOCA, f77_aty(f77_sty[f77_nsym]), -1, -1,
                                 0 - f77_frame, NULL);
    f77_alloca_add(f77_sval[f77_nsym], 0 - f77_frame);
    f77_nsym = f77_nsym + 1;
    if (!f77_decls_open && f77_hc_host == f77_cur_unit && f77_inline_depth == 0 && f77_hc_has(nm))
        f77_host_late(f77_nsym - 1);
    return f77_nsym - 1;
}

/* A fresh anonymous local of type `ty`: a statement-function actual.
 * Never looked up by name, so no scope or IMPLICIT NONE concerns. */
static void f77_realloc_sym(int s);
static int f77_sym_temp(int ty) {
    int s;
    if (f77_nsym >= F77_MAX_SYM) { f77_error("too many symbols"); return 0; }
    s = f77_nsym;
    strcpy(f77_sname[s], "%T");
    f77_sty[s] = ty;
    f77_srank[s] = 0;
    f77_sarg[s] = 0;
    f77_shi[s] = -1;
    f77_scom[s] = 0;
    f77_ssaved[s] = 0;
    f77_sgidx[s] = -1;
    f77_sgoff[s] = 0;
    f77_sparam[s] = 0;
    f77_styped[s] = 1;
    f77_sstored[s] = 0;
    f77_slen[s] = 1;
    f77_slenv[s] = -1;
    f77_spstr[s] = -1;
    f77_sexternal[s] = 0;
    f77_sauto[s] = 0;
    f77_slenx[s] = 0;
    f77_slink[s] = NULL;
    f77_sme[s] = -1;
    f77_sassoc[s] = 0;
    f77_sopt[s] = 0;
    f77_sptr[s] = 0;
    f77_starg[s] = 0;
    f77_scalc[s] = 0; f77_sintout[s] = 0; f77_sdeclared[s] = 0; f77_sparr[s] = 0;
    f77_shost[s] = 0;
    f77_sdt[s] = -1;
    f77_salloc[s] = 0;
    f77_sashape[s] = 0;
    f77_shidden[s] = 0;
    f77_sintrinsic[s] = 0;
    f77_slog[s] = 0;
    f77_snar[s] = 0;
    { int d; d = 0; while (d < F77_MAX_RANK) { f77_sextsym[s][d] = -1; f77_slov[s][d] = -1; d = d + 1; } }
    f77_frame = f77_frame + f77_tysize(ty);
    f77_sval[s] = hi_emit(HI_ALLOCA, f77_aty(ty), -1, -1, 0 - f77_frame, NULL);
    f77_alloca_add(f77_sval[s], 0 - f77_frame);
    f77_nsym = f77_nsym + 1;
    f77_realloc_sym(s);
    return s;
}

/* --- program units --------------------------------------------------- */

#define F77_UNIT_PROGRAM 0
#define F77_UNIT_SUBR    1
#define F77_UNIT_FUNC    2
#define F77_UNIT_BDATA   3     /* BLOCK DATA: declarations only */
#define F77_UNIT_MODULE  4     /* MODULE (Fortran 90): its specification part, an empty function */
#define F77_MAX_UNIT     256
#define F77_MAX_LINK     (3 * F77_MAX_NAME)

static char f77_uname[F77_MAX_UNIT][F77_MAX_NAME];
/* Fortran 90 hosts.  A module procedure's host is its MODULE, an internal
 * procedure's the unit whose CONTAINS it follows (-1: none).  Such a unit
 * is linked under a name no Fortran name can be, MOD.PROC or HOST.PROC --
 * reference LAPACK has an external SISNAN beside LA_XISNAN's, and an
 * external SLAISNAN beside SISNAN's internal one -- and is seen by name
 * only from its host and the host's other procedures (and, for a module
 * procedure, where a USE brings it). */
static int  f77_uhosted[F77_MAX_UNIT];  /* the scan read a constant of its host's for it (f77_scan_const) */
static int  f77_uhost[F77_MAX_UNIT];
/* A host's statement functions, ",A,B,": an internal procedure that
 * uses one is refused by name, not left to call an external of that
 * name the linker cannot find (do_iterator_2.f90). */
static char f77_ustf_names[F77_MAX_UNIT][256];
static void f77_host_stf_check(char *nm) {
    int h;
    char key[F77_MAX_NAME + 2];
    char m[F77_MAX_NAME + 80];
    if (f77_inline_depth > 0 || f77_cur_unit < 0) return;
    h = f77_uhost[f77_cur_unit];
    if (h < 0) return;
    sprintf(key, ",%s,", nm);
    if (!strstr(f77_ustf_names[h], key)) return;
    sprintf(m, "%s is its host's statement function: using one in an internal procedure is not supported", nm);
    f77_error(m);
}
static char f77_ulink[F77_MAX_UNIT][F77_MAX_LINK];

/* modules (Fortran 90): see f77_mod_snapshot */
#define F77_MAX_MOD    64
#define F77_MAX_MODENT 4096
#define F77_ME_PARAM   1
#define F77_ME_PROC    2
#define F77_ME_GENERIC 3
#define F77_ME_VAR     4   /* a module variable: in a block (me_str), at an offset (f77_me_off) */
#define F77_ME_HVAR    5   /* a host's variable through its table: the slot of its address (f77_me_off) */
#define F77_ME_TYPE    6   /* a derived type: f77_me_ival its index */
static int    f77_nmod;
static char   f77_mod_name[F77_MAX_MOD][F77_MAX_NAME];
static int    f77_mod_unit[F77_MAX_MOD];         /* its unit in this file, -1 if read */
static int    f77_nme;
static int    f77_me_mod[F77_MAX_MODENT];
static int    f77_me_home[F77_MAX_MODENT];       /* the module whose procedures a generic names */
static char   f77_me_name[F77_MAX_MODENT][F77_MAX_NAME];
static int    f77_me_kind[F77_MAX_MODENT];
static int    f77_me_ty[F77_MAX_MODENT];         /* a PARAMETER's type, a FUNCTION's result's */
static int    f77_me_log[F77_MAX_MODENT];
static int    f77_me_ival[F77_MAX_MODENT];       /* PARAMETER: value; CHARACTER: length */
static double f77_me_d[F77_MAX_MODENT];
static double f77_me_d2[F77_MAX_MODENT];
static char  *f77_me_str[F77_MAX_MODENT];        /* CHARACTER value; link name; a generic's specifics */
static int    f77_me_pkind[F77_MAX_MODENT];      /* F77_UNIT_SUBR or F77_UNIT_FUNC */
static int    f77_me_nargs[F77_MAX_MODENT];
static int    f77_me_argty[F77_MAX_MODENT][16];  /* a dummy's type (f77_gty), +16 for an array, +256*rank
                                                   * assumed-shape, +4096*rank any array (the rank generics
                                                   * are resolved by) */
static int    f77_me_rrank[F77_MAX_MODENT];      /* an array-valued FUNCTION: its result's rank; a variable's */
static int    f77_me_off[F77_MAX_MODENT];        /* a variable: its offset in the block */
static int    f77_me_nar[F77_MAX_MODENT];        /* ... INTEGER*2, LOGICAL*1 (f77_snar) */
static int    f77_me_alloc[F77_MAX_MODENT];      /* ... ALLOCATABLE 1, POINTER 2; TARGET +4 */
static int    f77_me_vdt[F77_MAX_MODENT];        /* ... a structure's type */
static int    f77_me_pa[F77_MAX_MODENT];         /* ... a PARAMETER array's values (f77_cxp; me_alloc +8), or -1 */
static int    f77_me_pan[F77_MAX_MODENT];        /* ... how many (a structure PARAMETER's component values) */
static int    f77_me_lo[F77_MAX_MODENT][F77_MAX_RANK];
static int    f77_me_ext[F77_MAX_MODENT][F77_MAX_RANK];   /* HVAR: below 0, -(slot + 1): the call's */
static int    f77_me_ashape[F77_MAX_MODENT];     /* HVAR: assumed-shape, its descriptor's address */
static int    f77_me_lenslot[F77_MAX_MODENT];    /* HVAR: an assumed length's slot, or -1 */
static int    f77_me_assoc = 2;                  /* f77_me_bind's: 1 host association, 2 USE */
static int    f77_me_private[F77_MAX_MODENT];    /* PRIVATE: its module's own, not a USE's */
static char  *f77_me_dnames[F77_MAX_MODENT];     /* a procedure's dummies' names, space-separated */
static int    f77_me_iface[F77_MAX_MODENT];      /* a procedure an interface body describes */
static int    f77_me_elem[F77_MAX_MODENT];       /* an ELEMENTAL procedure (Fortran 95) */
static int    f77_me_argdt[F77_MAX_MODENT][16];  /* a dummy's derived type, or -1 */
#define F77_ARG_OPT 65536                        /* f77_me_argty: an OPTIONAL dummy */
#define F77_ARG_PTR 131072                       /* ... a POINTER one */
#define F77_ARG_LOG 32                           /* ... a LOGICAL one: TY_INT too, and another type */
#define F77_ARG_TY  (15 + F77_ARG_LOG)           /* ... its type */
/* A type as generics tell types apart (F90 14.1.2.3): LOGICAL is not
 * INTEGER; a symbol's; a dummy symbol as f77_me_argty holds it. */
static int f77_gty(int ty, int lg) { return ty == TY_INT && lg ? ty + F77_ARG_LOG : ty; }
static int f77_sym_gty(int s) { return f77_gty(f77_sty[s], f77_slog[s]); }
static int f77_sym_argty(int s) {
    return f77_sym_gty(s) + (f77_srank[s] > 0 ? 16 : 0) + (f77_sashape[s] ? 256 * f77_srank[s] : 0)
           + 4096 * f77_srank[s] + (f77_sopt[s] ? F77_ARG_OPT : 0) + (f77_sptr[s] ? F77_ARG_PTR : 0);
}
/* PUBLIC and PRIVATE (Fortran 90 5.2.3): the module being compiled says
 * them in its specification part (f77_vis_*); its snapshot keeps them per
 * module (f77_mvis_*) for its procedures, entered after it. */
#define F77_MAX_VIS 2048
static char   f77_vis_name[F77_MAX_VIS][F77_MAX_NAME];
static int    f77_vis_priv[F77_MAX_VIS];
static int    f77_vis_mod[F77_MAX_VIS];          /* -1 while its module is being compiled */
static int    f77_nvis;
static int    f77_vis_default;                   /* the module being compiled: PRIVATE alone said */
static int    f77_mvis_default[64];
/* the generics a unit's INTERFACE blocks name, until its snapshot */
static char   f77_gi_name[32][F77_MAX_NAME];
static char   f77_gi_spec[32][512];
static int    f77_gi_n;
/* per unit: its implicit typing at the end, for the units it hosts */
static int    f77_uimp_map[F77_MAX_UNIT][26];
static int    f77_uimp_len[F77_MAX_UNIT][26];
static int    f77_uimp_log[F77_MAX_UNIT][26];
static int    f77_uimp_nar[F77_MAX_UNIT][26];
static int    f77_uimp_none[F77_MAX_UNIT];

static int f77_generic_pick(int g, int *tys, int n);
static int  f77_ukind[F77_MAX_UNIT];
static int  f77_upos[F77_MAX_UNIT];    /* source offset of the header */
static int  f77_uline[F77_MAX_UNIT];
static int  f77_urty[F77_MAX_UNIT];    /* FUNCTION result type */
static int  f77_urpend[F77_MAX_UNIT];  /* ... its kind not told by the scan (REAL(K), K not found) */
static int  f77_urlen[F77_MAX_UNIT];   /* CHARACTER FUNCTION result length, -1 = (*), F77_LEN_PEND */
#define F77_LEN_PEND (-3)              /* ... not told by the scan (a name it has not), see f77_ultext */
static int  f77_urlog[F77_MAX_UNIT];   /* LOGICAL FUNCTION */
static int  f77_urnar[F77_MAX_UNIT];   /* INTEGER*2 or LOGICAL*1 FUNCTION: f77_snar of the result */
static int  f77_urrank[F77_MAX_UNIT];  /* an array-valued FUNCTION: its result's rank (the scan's) */
static int  f77_urecur[F77_MAX_UNIT];  /* RECURSIVE (Fortran 90) */
static int  f77_upure[F77_MAX_UNIT];   /* PURE (Fortran 95); ELEMENTAL is PURE too */
static int  f77_uelem[F77_MAX_UNIT];   /* ELEMENTAL (Fortran 95) */
static char f77_uresult[F77_MAX_UNIT][F77_MAX_NAME];   /* a FUNCTION's RESULT name, or "" */
static char f77_urtn[F77_MAX_UNIT][F77_MAX_NAME];      /* a FUNCTION of a derived type: the type's name */
static int  f77_urdt[F77_MAX_UNIT];                    /* ... and 1 + the type, once the unit is compiled: its caller
                                                        * may know the type by another name (USE M, POINT => PT) */
static char f77_hdr_tname[F77_MAX_NAME];               /* TYPE(name) FUNCTION: the name */
/* The name of FUNCTION u's result variable: its RESULT's, else its own. */
static char *f77_unit_rname(int u) { return f77_uresult[u][0] ? f77_uresult[u] : f77_uname[u]; }
/* ENTRY: a secondary entry into a subprogram is compiled as a unit of
 * its own -- the parent's declarations, then the statements from the
 * ENTRY to END -- with f77_uentry_parent naming the parent (-1 for an
 * ordinary unit).  In a FUNCTION the entry names and the function
 * name all denote the one result, by aliasing. */
static int  f77_uentry_parent[F77_MAX_UNIT];

/* The unit whose text is being compiled: an ENTRY's is its parent's,
 * and what phase 1 collected from the text (FORMATs, ASSIGNed labels,
 * escaping names) is filed under the parent. */
static int f77_text_unit(void) {
    return f77_uentry_parent[f77_cur_unit] >= 0 ? f77_uentry_parent[f77_cur_unit] : f77_cur_unit;
}
/* The dummies of every unit of an ENTRY family, collected in phase 1:
 * the shared statements name them all, so when one unit of the family
 * is compiled the dummies of the OTHER units are created as phantoms
 * -- by-reference symbols whose address is a frame slot -- so the
 * text compiles (to code that is never reached with them undefined)
 * instead of taking F(X) for a call to an external function F. */
#define F77_MAX_FAMD 512
static char f77_famd_name[F77_MAX_FAMD][F77_MAX_NAME];
static int  f77_famd_unit[F77_MAX_FAMD];
static int  f77_famd_as[F77_MAX_FAMD];     /* its rank, when an assumed-shape array (the scan) */
static int  f77_famd_opt[F77_MAX_FAMD];    /* OPTIONAL (the scan) */
static int  f77_famd_char[F77_MAX_FAMD];   /* CHARACTER: a hidden length travels for it (the scan) */
static int  f77_famd_ptr[F77_MAX_FAMD];    /* POINTER: its slot is passed (the scan) */
static char *f77_famd_tytext[F77_MAX_FAMD]; /* its type statement's type, as text (the scan), or NULL */
static int  f77_famd_rank[F77_MAX_FAMD];   /* its rank, any shape (the scan) */
static int  f77_act_pslot;                 /* an actual that is a POINTER: its slot, or -1 */
static int  f77_nfamd;
static int  f77_hdr_clen;              /* length seen by f77_function_kw_end; -2 = at f77_hdr_clen_off */
static int  f77_hdr_clen_off;
static int  f77_hdr_log;
static int  f77_hdr_len;              /* REAL*8 FUNCTION: the *n seen by f77_function_kw_end, else 0 */
static int  f77_hdr_kind_off;         /* REAL(k) FUNCTION: the kind selector's '(' , else -1 */
static char f77_ukname[F77_MAX_UNIT][F77_MAX_NAME];
#define F77_MAX_LTEXT 64
static char f77_ultext[F77_MAX_UNIT][F77_MAX_LTEXT];  /* F77_LEN_PEND: the length's text, see f77_scan_clen */
static int f77_clen_a;                 /* the length expression f77_char_len or f77_char_sel last read: */
static int f77_clen_b;                 /* lx_stmt[a..b), a < 0 for none */   /* REAL(WP) FUNCTION, WP not known to the scan: the name */
static int  f77_nunit;

/* Create a symbol whose storage is a by-reference dummy argument: its
 * value is the ADDRESS of the actual, delivered in an argument
 * register.  Deliberately NOT registered in hl_ainst -- it is not an
 * alloca, and listing it there would offer it to mem2reg, which would
 * then rewrite loads through it into the address itself. */
static int f77_sym_param(char *nm, int index) {
    int s;
    if (f77_nsym >= F77_MAX_SYM) { f77_error("too many symbols"); return 0; }
    s = f77_nsym;
    strcpy(f77_sname[s], nm);
    f77_sty[s] = f77_implicit_ty(nm);
    f77_srank[s] = 0;
    f77_sarg[s] = 1;
    f77_shi[s] = -1;
    f77_scom[s] = 0;
    f77_ssaved[s] = 0;
    f77_sgidx[s] = -1;
    f77_sgoff[s] = 0;
    f77_sparam[s] = 0;
    f77_styped[s] = 0;
    f77_sstored[s] = 0;
    f77_slen[s] = 1;
    f77_slenv[s] = -1;
    f77_spstr[s] = -1;
    f77_sexternal[s] = 0;
    f77_sauto[s] = 0;
    f77_slenx[s] = 0;
    f77_slink[s] = NULL;
    f77_sme[s] = -1;
    f77_sassoc[s] = 0;
    f77_sopt[s] = 0;
    f77_sptr[s] = 0;
    f77_starg[s] = 0;
    f77_scalc[s] = 0; f77_sintout[s] = 0; f77_sdeclared[s] = 0; f77_sparr[s] = 0;
    f77_shost[s] = 0;
    f77_sdt[s] = -1;
    f77_salloc[s] = 0;
    f77_sashape[s] = 0;
    f77_shidden[s] = 0;
    f77_sintrinsic[s] = 0;
    f77_slog[s] = 0;
    f77_snar[s] = 0;
    if (f77_imp_ready && nm[0] >= 'A' && nm[0] <= 'Z') {
        if (f77_sty[s] == TY_CHAR) f77_slen[s] = f77_imp_len[nm[0] - 'A'];
        f77_slog[s] = f77_imp_log[nm[0] - 'A'];
        f77_snar[s] = f77_imp_nar[nm[0] - 'A'];
    }
    { int d; d = 0; while (d < F77_MAX_RANK) { f77_sextsym[s][d] = -1; f77_slov[s][d] = -1; d = d + 1; } }
    f77_sval[s] = hi_emit(HI_PARAM, HL_ADDR_TY, -1, -1, index, NULL);
    f77_nsym = f77_nsym + 1;
    return s;
}

/* Total element count of a shaped symbol. */
static int f77_sym_nelem(int s) {
    int n;
    int k;
    n = 1;
    k = 0;
    while (k < f77_srank[s]) { n = n * f77_sext[s][k]; k = k + 1; }
    return n;
}

/* (Re)allocate a symbol's frame slot once its type and shape are known.
 * Declarations arrive after the implicit-typing allocation, so the slot
 * is simply re-issued at the end of the frame; the earlier bytes are
 * abandoned, which costs a few words in exchange for not needing a
 * second pass over the declarations. */
/* A symbol's storage: its elements, or an ALLOCATABLE's descriptor. */
static int f77_sym_nelem(int s);
static int f77_storage_bytes(int s) {
    if (f77_sptr[s]) return f77_srank[s] == 0 ? 4 : 4 + 12 * f77_srank[s];
    if (f77_salloc[s]) return 4 + 8 * f77_srank[s];
    return f77_esize(s) * f77_sym_nelem(s);
}

/* Storage worth deferring (f77_realloc_sym): an array, a CHARACTER or a
 * structure -- not a numeric scalar, whose slot the SSA promoter takes
 * and whose halves may be split. */
static int f77_large(int s) {
    if (f77_sarg[s] || f77_salloc[s] || f77_sptr[s]) return 0;
    return f77_srank[s] > 0 || f77_storage_bytes(s) > 16;
}

/* The declaration part has closed and f77_layout_static has bound what is
 * static: frame bytes for the large symbols that are not. */
static void f77_place_large(void) {
    int s; int i; int bytes;
    for (s = f77_scope_base; s < f77_nsym; s++) {
        if (!f77_large(s) || f77_sgidx[s] >= 0 || f77_scom[s] || f77_sparam[s]) continue;
        if (f77_sval[s] < 0 || h_kind[f77_sval[s]] != HI_ALLOCA) continue;
        bytes = (f77_storage_bytes(s) + 3) & ~3;
        if (bytes <= 4) continue;                  /* the placeholder is enough */
        f77_frame = f77_frame + bytes;
        h_val[f77_sval[s]] = 0 - f77_frame;
        for (i = 0; i < hl_nalloca; i++)
            if (hl_ainst[i] == f77_sval[s]) hl_aoff[i] = 0 - f77_frame;
    }
}

static void f77_realloc_sym(int s) {
    int bytes;
    if (f77_sauto[s] && !f77_decls_open) return;     /* its storage is allocated */
    f77_shi[s] = -1;
    if (f77_sarg[s]) {
        /* By-reference dummy: storage belongs to the caller.  Only the
         * type and shape are recorded here.  A dummy the inliner bound
         * to an actual (f77_bind_actual) shares the caller's own
         * value -- often a local's alloca -- whose type must stay the
         * local's: retyped to an address, the SSA promoter saw its
         * double loads as type puns and left it in memory. */
        if (h_kind[f77_sval[s]] == HI_PARAM) h_ty[f77_sval[s]] = HL_ADDR_TY;
        return;
    }
    bytes = f77_storage_bytes(s);
    bytes = (bytes + 3) & ~3;             /* keep the frame word-aligned */
    /* A main program's array is static (f77_layout_static): its slot
     * is only a placeholder until then. */
    if (f77_srank[s] > 0 && !f77_salloc[s] && f77_ukind[f77_cur_unit] == F77_UNIT_PROGRAM) bytes = 4;
    /* And anything large is a placeholder while the declaration part is
     * open, in every unit: where it will live is not known until the part
     * closes.  COMMON, SAVE, DATA and EQUIVALENCE make it static, and its
     * frame bytes, given here, were never given back -- a subroutine that
     * declared COMMON /LCS/ X0(3,100000), XIN(3,100000) had a 4.8 MB frame
     * it used none of, on a 64 KB stack.  It ran: the DBT does not check
     * the stack's lower bound (docs/SPEC.md 6.2 leaves the gap between
     * regions to the engine), and nothing was written there but the saved
     * registers.  The reference interpreter faults, which is how
     * gfortran's pr45578.f90 came to light under its memcheck mode.
     * f77_place_large gives what is still on the stack its bytes. */
    if (f77_decls_open && f77_large(s)) bytes = 4;
    f77_frame = f77_frame + bytes;
    h_val[f77_sval[s]] = 0 - f77_frame;
    h_ty[f77_sval[s]] = f77_salloc[s] ? TY_INT : f77_aty(f77_sty[s]);
    hl_aoff[hl_nalloca - 1] = 0 - f77_frame;

    /* Scalar double or complex: give the hi word its own promotable slot. */
    if (f77_split_on < 0) f77_split_on = getenv("F77_NO_SPLIT") ? 0 : 1;
    if (f77_split_on && f77_srank[s] == 0 && f77_ispair(f77_sty[s]) &&
        !f77_name_escapes(f77_text_unit(), f77_sname[s]) &&
        !(f77_hc_host == f77_cur_unit && f77_inline_depth == 0 && f77_hc_has(f77_sname[s]))) {   /* its internal procedures' too: whole */
        int wty;
        wty = f77_sty[s] == TY_CPLX ? TY_FLOAT : TY_INT;
        h_ty[f77_sval[s]] = wty;                    /* lo word only */
        f77_shi[s] = hi_emit(HI_ALLOCA, wty, -1, -1,
                             0 - f77_frame + 4, NULL);
        f77_alloca_add(f77_shi[s], 0 - f77_frame + 4);
        f77_split_count = f77_split_count + 1;
    }
    {
        /* Keep the alloca registry entry pointing at this symbol's
         * instruction, wherever it landed. */
        int i;
        i = 0;
        while (i < hl_nalloca) {
            if (hl_ainst[i] == f77_sval[s]) hl_aoff[i] = 0 - f77_frame;
            i = i + 1;
        }
    }
}

/* --- statement labels ----------------------------------------------- */

#define F77_MAX_LABEL 512
static int f77_lnum[F77_MAX_LABEL];
static int f77_lblk[F77_MAX_LABEL];
static signed char f77_ldef[F77_MAX_LABEL];   /* a statement carries it */
static signed char f77_lendif[F77_MAX_LABEL]; /* ... an END IF, now behind: its IF construct is closed */
static int f77_nlabel;

/* Block for a label, created on first mention so forward GOTOs work. */
#define F77_DEL_ENDIF "a branch to an END IF from outside its IF construct"
static int f77_label_blk(int n) {
    int i;
    i = f77_label_base;
    while (i < f77_nlabel) {
        if (f77_lnum[i] == n) {
            if (f77_lendif[i]) f77_deleted(F77_DEL_ENDIF);
            return f77_lblk[i];
        }
        i = i + 1;
    }
    if (f77_nlabel >= F77_MAX_LABEL) { f77_error("too many labels"); return 0; }
    f77_lnum[f77_nlabel] = n;
    f77_lblk[f77_nlabel] = hir_new_block();
    f77_ldef[f77_nlabel] = 0;
    f77_lendif[f77_nlabel] = 0;
    f77_nlabel = f77_nlabel + 1;
    return f77_lblk[f77_nlabel - 1];
}

/* A label the unit refers to (GO TO, DO, IF, END=) but no statement
 * carries is an error: its block was made on first mention and, left
 * empty, fell through to whatever came next.  (Found by fort370.) */
static void f77_label_check(void) {
    int i;
    char msg[64];
    i = f77_label_base;
    while (i < f77_nlabel) {
        if (!f77_ldef[i]) {
            sprintf(msg, "statement label %d is referred to but never defined", f77_lnum[i]);
            f77_error(msg);
        }
        i = i + 1;
    }
}

/* --- FORMAT statements ----------------------------------------------- */

/* A FORMAT may appear anywhere in the unit, including after the WRITE
 * that names it, so phase 1 collects them all before any code is
 * emitted.  The format text is interned verbatim (parens included) and
 * handed to the runtime, which interprets it -- see runtime/libf77.c
 * for why this cannot be expanded inline. */
#define F77_MAX_FORMAT 256
static int f77_flabel[F77_MAX_FORMAT];
static int f77_funit[F77_MAX_FORMAT];   /* owning program unit */
static int f77_fstr[F77_MAX_FORMAT];    /* string-pool index */
static int f77_nformat;
static int f77_cur_unit;               /* set while compiling a unit */

static int f77_find_format(int label) {
    int i;
    i = 0;
    while (i < f77_nformat) {
        if (f77_flabel[i] == label && f77_funit[i] == f77_text_unit())
            return f77_fstr[i];
        i = i + 1;
    }
    return -1;
}

/* --- control stack (DO loops and block IFs) ------------------------- */

#define F77_CTL_DO 1
#define F77_CTL_IF 2
#define F77_CTL_WHERE 3   /* a WHERE construct: its mask is f77_where_* */
#define F77_CTL_SELECT 4  /* SELECT CASE: f77_stmt_select */
#define F77_CTL_FORALL 5  /* FORALL, statement or construct: f77_fa_* */
#define F77_MAX_CTL 64

static int ctl_kind[F77_MAX_CTL];
static int ctl_label[F77_MAX_CTL];   /* DO: terminal statement label */
static int ctl_var[F77_MAX_CTL];     /* DO: symbol index */
static int ctl_step[F77_MAX_CTL];    /* DO: HIR value of the step */
static int ctl_stephi[F77_MAX_CTL];  /* DO: hi word of a DOUBLE step */
static int ctl_trip[F77_MAX_CTL];    /* DO: alloca holding the trip count */
static int ctl_test[F77_MAX_CTL];    /* DO: test block */
static int ctl_body[F77_MAX_CTL];    /* DO: body head, the rotated back edge */

static int ctl_exit[F77_MAX_CTL];    /* DO/IF: block after the construct */
static int ctl_cont[F77_MAX_CTL];    /* DO: the step, made by the first CYCLE (-1: none) */
static int ctl_else[F77_MAX_CTL];    /* IF: pending else block */
static int ctl_lab0[F77_MAX_CTL];    /* IF/DO: the labels the unit knew when it opened (f77_nlabel) */
static char ctl_name[F77_MAX_CTL][64]; /* DO/IF: its construct name, or "" */
/* SELECT CASE: the selector (ctl_var its value, ctl_stephi a CHARACTER
 * one's length), its kind (0 INTEGER, 1 LOGICAL, 2 CHARACTER), the
 * pending test (ctl_else), CASE DEFAULT's block, whether a CASE's body
 * is being compiled, and where its case values start among f77_cs_*. */
static int ctl_skind[F77_MAX_CTL];
static int ctl_sdef[F77_MAX_CTL];
static int ctl_sbody[F77_MAX_CTL];
static int ctl_cs0[F77_MAX_CTL];
static int ctl_n;

/* The unit's construct names (Fortran 90): each names one construct and
 * nothing else in the unit -- no other construct, no variable (gfortran
 * refuses both).  Not kept for a spliced callee's text, which was
 * checked when its own unit was compiled, and whose names are not the
 * caller's. */
#define F77_MAX_CNAME 256
static char f77_cnames[F77_MAX_CNAME][64];
static int f77_ncname;
static int f77_is_cname(char *nm) {
    int i;
    for (i = 0; i < f77_ncname; i++) if (strcmp(f77_cnames[i], nm) == 0) return 1;
    return 0;
}

/* Floor for f77_close_do.  A spliced callee raises it so that a label
 * in the callee can never close a DO belonging to the caller: DGEFA has
 * a statement labelled 70 and is inlined inside main's `DO 70`, and
 * without this floor parsing the callee's label popped the CALLER's
 * loop off the control stack. */
static int f77_ctl_base;

/* A reference to unit u, named nm, from inside a FORALL or a PURE
 * procedure: u must be PURE (F95 7.5.4.1, 12.6), as an ELEMENTAL one
 * is.  A spliced unit's references were judged where it was compiled. */
static void f77_pure_ref(int u, char *nm) {
    int k; int in_fa;
    char m[F77_MAX_NAME + 64];
    if (u < 0 || f77_upure[u] || f77_inline_depth != 0) return;
    in_fa = 0;
    for (k = f77_ctl_base; k < ctl_n; k++) if (ctl_kind[k] == F77_CTL_FORALL) in_fa = 1;
    if (in_fa) sprintf(m, "%s is not PURE: a FORALL refers only to PURE procedures", nm);
    else if (f77_cur_unit >= 0 && f77_upure[f77_cur_unit])
        sprintf(m, "%s is not PURE: a PURE procedure refers only to PURE procedures", nm);
    else return;
    f77_error(m);
}

static void f77_ctl_reset(void) { ctl_n = 0; f77_ctl_base = 0; f77_ncname = 0; f77_where_tmp = -1; f77_where_sp = 0; }

/* --- expression lowering -------------------------------------------- */

static int ex_ty;     /* type of the value most recently produced */
static int ex_hi;     /* its hi word, when ex_ty is TY_DOUBLE */

static int f77_expr(void);
static int f77_power(void);
/* An operand as f77_expr left it, for a defined operation. */
/* The actual arguments of one reference.  LAPACK's longest list is 40;
 * gfortran's pr25603 passes 72, which overran arrays of 64. */
#define F77_MAX_ACTUALS 256
#define F77_OPND_N 6
#define F77_OPND(o, val) do { (o)[0] = (val); (o)[1] = ex_ty; (o)[2] = ex_hi; (o)[3] = ex_len; \
                              (o)[4] = ex_ty == TY_DERIVED ? ex_dt : -1; (o)[5] = ex_log; } while (0)
static int f77_op_try1(int tok, int *x, int *res);
static void f77_opnd_check(int *x, int *y, int want);
static int f77_op_try2(int tok, int *x, int *y, int *res);
static int f77_op_defined(char *nm, int n, int *x, int *y);
static int f77_find_func(char *nm);
static int f77_transfer_expr(int nm_at);
static int f77_actual_addr(void);
static int f77_actual(int el);
static int f77_elem_ref(char *nm, int subr);
static void f77_hoist_actuals(void);
static int f77_naa;            /* array actuals recorded (f77_aa_*) */
static int f77_act_aa;         /* the last f77_actual_addr's entry, or -1 */
static void f77_actuals_final(int *addrs, int *aas, int nargs, int u, int e, int *pss);
static void f77_kw_take(char *kw);
static void f77_kw_skip(char *kw);
static int f77_hconst(int v, int *out);
static int f77_generic_pick_kw(int g, int *tys, char kws[][F77_MAX_NAME], int n);
static int f77_callee_dummies(int u, int e, char names[][F77_MAX_NAME], int *opt, int *isch);
static int f77_me_find(int m, char *nm);
static int f77_generic_all_afn(int g);
static int f77_cur_dummy(char *nm);
static int f77_actuals_order(int u, int e, char *nm, int *addrs, int *lens, int *tys, int *aas,
                             char kws[][F77_MAX_NAME], int *pn, int *pss);
static int f77_tfree_mark(void);
static int f77_implied_do(void (*items)(int, int));
static int f77_is_inquiry(char *nm);
static int f77_inquiry(char *nm, int t, int *iv, double *dv);
static int f77_const_int(int *v);
static int f77_kind_ty(int ty, int k);
static int f77_int_kind_arg(void);
static void f77_tfree_to(int mark);
static int f77_urty_of(int u);
static int f77_load_at(int addr, int ty);
static int f77_load_sym(int s);
static int f77_mty(int s);
static void f77_store_sym_val(int s, int v, int vty, int vhi);
static void f77_store_at(int addr, int ty, int v, int vty, int vhi);
static int f77_can_inline(int u);
static int f77_inline_unit_body(int u, int *addrs, int nargs);
static int f77_find_unit(char *nm);
static int f77_stmt_is_declaration(int cls);
static void f77_emit_copyin(void);
static void f77_emit_copyout(void);

/* DOUBLE PRECISION on SLOW-32 is a PAIR of 32-bit values: the lo word is
 * the expression's value and the hi word travels beside it.  Operations
 * are emitted as calls to the __fp64_* helpers, every one of which the
 * backend recognises and replaces with inline hardware FP instructions
 * (hcg_fp64_kind / hcg_fp64_emit) -- so despite looking like libcalls
 * here, no call survives to the assembly.
 *
 * The hi word must be captured immediately after each subexpression:
 * the next emission overwrites the side channel. */

/* Is this lo/hi value pair the fp64 constant +2.0 (0x4000000000000000)? */
static int f77_fp64_is_two(int lo, int hi) {
    return lo >= 0 && hi >= 0 &&
           h_kind[lo] == HI_ICONST && h_val[lo] == 0 &&
           h_kind[hi] == HI_ICONST && h_val[hi] == 1073741824;
}

static int f77_fp64_call2(char *name, int alo, int ahi, int blo, int bhi, int *rhi) {
    int cb;
    int r;
    /* 2.0*X and X*2.0 are exactly X+X in IEEE (scaling by a power of
     * two never rounds), and the rewrite deletes the constant: in a
     * loop that is two fewer remat instructions every iteration. */
    if (strcmp(name, "__fp64_mul") == 0) {
        if (f77_fp64_is_two(alo, ahi)) {
            alo = blo; ahi = bhi; name = "__fp64_add";
        } else if (f77_fp64_is_two(blo, bhi)) {
            blo = alo; bhi = ahi; name = "__fp64_add";
        }
    }
    cb = h_ncarg;
    f77_carg(alo, 0);
    f77_carg(ahi, 0);
    f77_carg(blo, 0);
    f77_carg(bhi, 0);
    r = hi_emit(HI_CALL, TY_INT, -1, -1, 4, name);
    h_cbase[r] = cb; f77_dtf_after(r);
    if (rhi) *rhi = hi_emit(HI_CALLHI, TY_INT, r, -1, 0, NULL);
    return r;
}

/* Unary operation on a double PAIR: exactly two argument words. */
static int f77_fp64_pair1(char *name, int alo, int ahi, int *rhi) {
    int cb;
    int r;
    cb = h_ncarg;
    f77_carg(alo, 0);
    f77_carg(ahi, 0);
    r = hi_emit(HI_CALL, TY_INT, -1, -1, 2, name);
    h_cbase[r] = cb; f77_dtf_after(r);
    if (rhi) *rhi = hi_emit(HI_CALLHI, TY_INT, r, -1, 0, NULL);
    return r;
}

static int f77_fp64_call1(char *name, int alo, int *rhi) {
    int cb;
    int r;
    cb = h_ncarg;
    f77_carg(alo, 0);
    r = hi_emit(HI_CALL, TY_INT, -1, -1, 1, name);
    h_cbase[r] = cb; f77_dtf_after(r);
    if (rhi) *rhi = hi_emit(HI_CALLHI, TY_INT, r, -1, 0, NULL);
    return r;
}

/* --- libm calls by their C names ---------------------------------------
 *
 * The transcendentals are REAL calls, and the name IS the contract:
 * slow32 and slow32-fast execute the Newton-series SLOW-32 code that
 * libs32.s32a links in, while slow32-dbt and qemu-tcg find these names
 * in the .s32x symbol table and substitute the host's native routines
 * at translation time.  A wrapper name would starve that machinery, so
 * these emit `sin`, `atan2`, `pow`, ... verbatim -- and, unlike the
 * __fp64_* pseudo-calls the backend inlines, they carry real ABI tags
 * (aligned pairs for doubles). */

/* A runtime function of a double a, a double b (b < 0: none) and ni
 * INTEGERs i1, i2, returning a double (its high word *rhi). */
static int f77_rt_d(char *name, int a, int ahi, int b, int bhi, int ni, int i1, int i2, int *rhi) {
    int cb; int r; int n;
    cb = h_ncarg;
    f77_carg(a, 1); f77_carg(ahi, 2); n = 2;
    if (b >= 0) { f77_carg(b, 1); f77_carg(bhi, 2); n = n + 2; }
    if (ni > 0) { f77_carg(i1, 0); n = n + 1; }
    if (ni > 1) { f77_carg(i2, 0); n = n + 1; }
    r = hi_emit(HI_CALL, TY_INT, -1, -1, n, name);
    h_cbase[r] = cb; f77_dtf_after(r);
    *rhi = hi_emit(HI_CALLHI, TY_INT, r, -1, 0, NULL);
    return r;
}
static int f77_libm_d1(char *name, int a, int ahi, int *rhi) {
    int cb;
    int r;
    cb = h_ncarg;
    f77_carg(a, 1);
    f77_carg(ahi, 2);
    r = hi_emit(HI_CALL, TY_INT, -1, -1, 2, name);
    h_cbase[r] = cb; f77_dtf_after(r);
    *rhi = hi_emit(HI_CALLHI, TY_INT, r, -1, 0, NULL);
    return r;
}

static int f77_libm_d2(char *name, int a, int ahi, int b, int bhi, int *rhi) {
    int cb;
    int r;
    cb = h_ncarg;
    f77_carg(a, 1);
    f77_carg(ahi, 2);
    f77_carg(b, 1);
    f77_carg(bhi, 2);
    r = hi_emit(HI_CALL, TY_INT, -1, -1, 4, name);
    h_cbase[r] = cb; f77_dtf_after(r);
    *rhi = hi_emit(HI_CALLHI, TY_INT, r, -1, 0, NULL);
    return r;
}

static int f77_libm_f1(char *name, int a) {
    int cb;
    int r;
    cb = h_ncarg;
    f77_carg(a, 0);
    r = hi_emit(HI_CALL, TY_FLOAT, -1, -1, 1, name);
    h_cbase[r] = cb; f77_dtf_after(r);
    return r;
}

static int f77_libm_f2(char *name, int a, int b) {
    int cb;
    int r;
    cb = h_ncarg;
    f77_carg(a, 0);
    f77_carg(b, 0);
    r = hi_emit(HI_CALL, TY_FLOAT, -1, -1, 2, name);
    h_cbase[r] = cb; f77_dtf_after(r);
    return r;
}

/* A DOUBLE literal is just its two words as constants. */
static int f77_dconst(double d, int *hi) {
    int w[2];
    memcpy(w, &d, 8);
    *hi = hi_emit(HI_ICONST, TY_INT, -1, -1, w[1], NULL);
    return hi_emit(HI_ICONST, TY_INT, -1, -1, w[0], NULL);
}

/* --- COMPLEX*16 values (TY_DCPLX: the address of 16 bytes) --------- */

static int f77_dcx_mark(int v);
static int f77_ndcxv;

/* A fresh 16-byte frame temporary. */
static int f77_dcx_temp(void) {
    int t;
    f77_frame = f77_frame + 16;
    t = hi_emit(HI_ALLOCA, TY_INT, -1, -1, 0 - f77_frame, NULL);
    f77_alloca_add(t, 0 - f77_frame);
    return t;
}

/* The address `off` bytes into a COMPLEX*16. */
static int f77_dcx_at(int addr, int off) {
    if (off == 0) return addr;
    return hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, off, NULL);
}

/* One part as a DOUBLE PRECISION value: part 0 the real, 1 the imaginary.
 * Returns the lo word, the hi word in *hi. */
static int f77_dcx_part(int addr, int part, int *hi) {
    int lo;
    lo = hi_emit(HI_LOAD, TY_INT, f77_dcx_at(addr, part * 8), -1, 0, NULL);
    *hi = hi_emit(HI_LOAD, TY_INT, f77_dcx_at(addr, part * 8 + 4), -1, 0, NULL);
    return lo;
}

/* A COMPLEX*16 value from two doubles: a fresh temporary's address. */
static int f77_dcx_make(int re, int rehi, int im, int imhi) {
    int t;
    t = f77_dcx_temp();
    hi_emit(HI_STORE, TY_INT, t, re, 0, NULL);
    hi_emit(HI_STORE, TY_INT, f77_dcx_at(t, 4), rehi, 0, NULL);
    hi_emit(HI_STORE, TY_INT, f77_dcx_at(t, 8), im, 0, NULL);
    hi_emit(HI_STORE, TY_INT, f77_dcx_at(t, 12), imhi, 0, NULL);
    return f77_dcx_mark(t);
}

/* Copy a COMPLEX*16 value's 16 bytes to `dst`.  All four words are read
 * before any is written, so dst may overlap src. */
static void f77_dcx_copy(int dst, int src) {
    int w[4];
    int k;
    if (dst == src) return;
    for (k = 0; k < 4; k++) w[k] = hi_emit(HI_LOAD, TY_INT, f77_dcx_at(src, 4 * k), -1, 0, NULL);
    for (k = 0; k < 4; k++) hi_emit(HI_STORE, TY_INT, f77_dcx_at(dst, 4 * k), w[k], 0, NULL);
}

/* The guard.  A COMPLEX*16 value is an address; one that reached code
 * written for the other types would be computed with as a word -- the
 * arithmetic dispatch falls through to INTEGER instructions -- and give
 * wrong code without a word.  So every instruction that IS such a value is
 * recorded (f77_dcx_mark: f77_load_at and f77_dcx_make make them all), and
 * when the unit's HIR is complete (f77.c's hl_func, before any pass) each
 * use of one must be as an address: the base of an ADDI, the address of a
 * LOAD or a STORE, or a call argument.  Any other use -- an operand of
 * arithmetic or a comparison, the value a STORE writes -- stops the unit. */
static int *f77_dcxv;
static int f77_dcxv_cap;

static int f77_dcx_mark(int v) {
    if (f77_ndcxv >= f77_dcxv_cap) {
        f77_dcxv_cap = f77_dcxv_cap ? f77_dcxv_cap * 2 : 256;
        f77_dcxv = (int *)realloc(f77_dcxv, (size_t)f77_dcxv_cap * sizeof(int));
        if (!f77_dcxv) { fdputs("f77: out of memory\n", 2); exit(1); }
    }
    f77_dcxv[f77_ndcxv++] = v;
    return v;
}

static void f77_desc_guard(void);
static void f77_dcx_guard(void) {
    char *is;
    int i;
    int k;
    f77_desc_guard();
    if (f77_ndcxv == 0) return;
    is = (char *)calloc((size_t)h_ninst + 1, 1);
    if (!is) { fdputs("f77: out of memory\n", 2); exit(1); }
    for (k = 0; k < f77_ndcxv; k++)
        if (f77_dcxv[k] >= 0 && f77_dcxv[k] < h_ninst) is[f77_dcxv[k]] = 1;
    f77_ndcxv = 0;
    for (i = 0; i < h_ninst; i++) {
        int bad;
        bad = 0;
        /* A branch keeps block numbers there: BR in src1, BRC (src1 its
         * condition) and JMPTAB in src2. */
        if (h_kind[i] != HI_BR && h_kind[i] != HI_BRC && h_kind[i] != HI_JMPTAB &&
            h_src2[i] >= 0 && h_src2[i] < h_ninst && is[h_src2[i]]) bad = 1;
        if (h_kind[i] != HI_BR &&
            h_src1[i] >= 0 && h_src1[i] < h_ninst && is[h_src1[i]] &&
            h_kind[i] != HI_ADDI && h_kind[i] != HI_LOAD && h_kind[i] != HI_STORE) bad = 1;
        if (bad) {
            if (getenv("F77_DCX_DEBUG")) fprintf(stderr, "dcx guard: inst %d kind %d src1 %d src2 %d\n", i, h_kind[i], h_src1[i], h_src2[i]);
            f77_error("COMPLEX*16 or a derived type is not supported in this context yet");
            free(is);
            return;
        }
    }
    /* A call argument: the runtime's COMPLEX*16 helpers take addresses,
     * and pass them as f77_dcx_arg's alias, never the value itself. */
    for (k = 0; k < h_ncarg; k++) {
        if (h_carg[k] >= 0 && h_carg[k] < h_ninst && is[h_carg[k]]) {
            if (getenv("F77_DCX_DEBUG")) fprintf(stderr, "dcx guard: call argument %d is inst %d\n", k, h_carg[k]);
            f77_error("COMPLEX*16 is not supported in this context yet");
            break;
        }
    }
    free(is);
}

/* Convert `v` (with hi word *hi when it is a double) from one type to
 * another, updating *hi in place. */
static int f77_rconst(double d);
static int f77_cvt(int v, int *hi, int from, int to) {
    if (from == to) return v;
    if (from == TY_CHAR || to == TY_CHAR) {
        f77_error("CHARACTER value where a numeric one is needed (or vice versa)");
        return v;
    }
    if (to == TY_DCPLX) {
        /* (x, 0D0), or each part of a COMPLEX widened */
        int re;
        int rehi;
        int im;
        int imhi;
        if (from == TY_CPLX) {
            rehi = -1;
            re = f77_cvt(v, &rehi, TY_FLOAT, TY_DOUBLE);
            imhi = -1;
            im = f77_cvt(*hi, &imhi, TY_FLOAT, TY_DOUBLE);
        } else {
            rehi = *hi;
            re = f77_cvt(v, &rehi, from, TY_DOUBLE);
            im = f77_dconst(0.0, &imhi);
        }
        *hi = -1;
        return f77_dcx_make(re, rehi, im, imhi);
    }
    if (from == TY_DCPLX) {
        /* the real part (F77 4.6), or each part narrowed to a COMPLEX */
        int re;
        int rehi;
        re = f77_dcx_part(v, 0, &rehi);
        if (to == TY_CPLX) {
            int im;
            int imhi;
            im = f77_dcx_part(v, 1, &imhi);
            re = f77_cvt(re, &rehi, TY_DOUBLE, TY_FLOAT);
            *hi = f77_cvt(im, &imhi, TY_DOUBLE, TY_FLOAT);
            return re;
        }
        *hi = rehi;
        return f77_cvt(re, hi, TY_DOUBLE, to);
    }
    if (to == TY_CPLX) {
        /* (x, 0.0) */
        v = f77_cvt(v, hi, from, TY_FLOAT);
        *hi = f77_rconst(0.0);
        return v;
    }
    if (from == TY_CPLX) {
        /* the real part, F77 4.6 */
        return f77_cvt(v, hi, TY_FLOAT, to);
    }
    if (to == TY_DOUBLE) {
        if (from == TY_INT)   return f77_fp64_call1("__fp64_cvt_itoD", v, hi);
        if (from == TY_FLOAT) return f77_fp64_call1("__fp64_cvt_ftoD", v, hi);
        return v;
    }
    if (from == TY_DOUBLE) {
        int cb;
        int r;
        cb = h_ncarg;
        f77_carg(v, 0);
        f77_carg(*hi, 0);
        r = hi_emit(HI_CALL, TY_INT, -1, -1, 2,
                    to == TY_INT ? "__fp64_cvt_DtoI" : "__fp64_cvt_DtoF");
        h_cbase[r] = cb; f77_dtf_after(r);
        h_ty[r] = to;
        return r;
    }
    if (from == TY_INT && to == TY_FLOAT)
        return hi_emit(HI_FCVT_ItoF, TY_FLOAT, v, -1, 0, NULL);
    if (from == TY_FLOAT && to == TY_INT)
        return hi_emit(HI_FCVT_FtoI, TY_INT, v, -1, 0, NULL);
    return v;
}

/* Back-compatible single-word convert (no doubles involved). */
static int f77_convert(int v, int from, int to) {
    int hi;
    hi = -1;
    return f77_cvt(v, &hi, from, to);
}

/* F77 mixed mode: DOUBLE beats REAL beats INTEGER. */
static int f77_balance(int *a, int *ahi, int aty, int *b, int *bhi, int bty) {
    if (aty == bty) return aty;
    /* COMPLEX*16 beats everything, and COMPLEX with DOUBLE PRECISION is
     * COMPLEX*16 (F77 forbids the mix; gfortran, IBM's FORTRAN and
     * fort370 give it this type). */
    if (aty == TY_DCPLX || bty == TY_DCPLX ||
        (aty == TY_CPLX && bty == TY_DOUBLE) || (aty == TY_DOUBLE && bty == TY_CPLX)) {
        *a = f77_cvt(*a, ahi, aty, TY_DCPLX);
        *b = f77_cvt(*b, bhi, bty, TY_DCPLX);
        return TY_DCPLX;
    }
    if (aty == TY_CPLX || bty == TY_CPLX) {
        *a = f77_cvt(*a, ahi, aty, TY_CPLX);
        *b = f77_cvt(*b, bhi, bty, TY_CPLX);
        return TY_CPLX;
    }
    if (aty == TY_DOUBLE || bty == TY_DOUBLE) {
        *a = f77_cvt(*a, ahi, aty, TY_DOUBLE);
        *b = f77_cvt(*b, bhi, bty, TY_DOUBLE);
        return TY_DOUBLE;
    }
    if (aty == TY_FLOAT || bty == TY_FLOAT) {
        *a = f77_cvt(*a, ahi, aty, TY_FLOAT);
        *b = f77_cvt(*b, bhi, bty, TY_FLOAT);
        return TY_FLOAT;
    }
    return TY_INT;
}

/* --- COMPLEX*16 arithmetic ------------------------------------------- */

/* A COMPLEX*16 value passed to one of the runtime's helpers: an alias of
 * the address (the guard allows the value itself only as an address, and
 * not as a call argument, which is how an unhandled use would look). */
static int f77_dcx_arg(int v) { return hi_emit(HI_ADDI, HL_ADDR_TY, v, -1, 0, NULL); }

static int f77_call_i(char *name, int nargs, int *args);

/* a op b, both COMPLEX*16, op one of + - * /.  + - * inline on the parts
 * with the double-precision primitives -- the product the textbook
 * (ar br - ai bi, ar bi + ai br), as gfortran computes it for finite
 * values; / in the runtime (f77_zdiv, Smith's method). */
static int f77_dcx_binop(int op, int a, int b) {
    int ar; int arh; int ai; int aih;
    int br; int brh; int bi; int bih;
    int re; int reh; int im; int imh;
    if (op == T_SLASH) {
        int args[3];
        int out;
        out = f77_dcx_temp();
        args[0] = f77_dcx_arg(out); args[1] = f77_dcx_arg(a); args[2] = f77_dcx_arg(b);
        f77_call_i("f77_zdiv", 3, args);
        return f77_dcx_mark(out);
    }
    ar = f77_dcx_part(a, 0, &arh); ai = f77_dcx_part(a, 1, &aih);
    br = f77_dcx_part(b, 0, &brh); bi = f77_dcx_part(b, 1, &bih);
    if (op == T_PLUS || op == T_MINUS) {
        char *f;
        f = op == T_PLUS ? "__fp64_add" : "__fp64_sub";
        re = f77_fp64_call2(f, ar, arh, br, brh, &reh);
        im = f77_fp64_call2(f, ai, aih, bi, bih, &imh);
    } else {
        int t1; int t1h; int t2; int t2h;
        t1 = f77_fp64_call2("__fp64_mul", ar, arh, br, brh, &t1h);
        t2 = f77_fp64_call2("__fp64_mul", ai, aih, bi, bih, &t2h);
        re = f77_fp64_call2("__fp64_sub", t1, t1h, t2, t2h, &reh);
        t1 = f77_fp64_call2("__fp64_mul", ar, arh, bi, bih, &t1h);
        t2 = f77_fp64_call2("__fp64_mul", ai, aih, br, brh, &t2h);
        im = f77_fp64_call2("__fp64_add", t1, t1h, t2, t2h, &imh);
    }
    return f77_dcx_make(re, reh, im, imh);
}

/* Integer constants are cached PER BASIC BLOCK.  CSE hashes on operand
 * instruction indices, so two identical expressions built from two
 * separately-emitted ICONSTs of the same value never match -- which is
 * why `(i-1)*8` was being recomputed once per array reference instead
 * of shared.  The cache is per-block, not per-function, so a reused
 * constant always dominates its uses. */
#define F77_KCACHE 64
static int f77_kval[F77_KCACHE];
static int f77_kinst[F77_KCACHE];
static int f77_nk;
static int f77_kblk = -1;

static int f77_iconst(int v) {
    int i;
    if (hl_cur_blk != f77_kblk) { f77_kblk = hl_cur_blk; f77_nk = 0; }
    i = 0;
    while (i < f77_nk) {
        if (f77_kval[i] == v) return f77_kinst[i];
        i = i + 1;
    }
    i = hi_emit(HI_ICONST, TY_INT, -1, -1, v, NULL);
    if (f77_nk < F77_KCACHE) {
        f77_kval[f77_nk] = v;
        f77_kinst[f77_nk] = i;
        f77_nk = f77_nk + 1;
    }
    return i;
}

/* REAL constant: f32 bits carried in an ICONST typed TY_FLOAT, which is
 * how the C compiler represents them too. */
static int f77_rconst(double d) {
    float f;
    int bits;
    f = (float)d;
    memcpy(&bits, &f, 4);
    return hi_emit(HI_ICONST, TY_FLOAT, -1, -1, bits, NULL);
}

/* Address of A(s1,s2,...).  Fortran is COLUMN-MAJOR and 1-based by
 * default, so the element offset is
 *
 *     (s1-lo1) + (s2-lo2)*n1 + (s3-lo3)*n1*n2 + ...
 *
 * i.e. the FIRST subscript varies fastest -- the opposite of C.  Any
 * lower bound is allowed (A(0:9), A(-5:5)); it is folded into the
 * subtraction, and constant subscripts fold away entirely downstream. */
/* Byte offset of element `off` (zero-based, linear) of symbol s. */
static int f77_elem_bytes(int s, int off) {
    int t;
    if (f77_sty[s] == TY_CHAR && f77_slen[s] < 0)
        return hi_emit(HI_MUL, TY_INT, off, f77_slenv[s], 0, NULL);
    t = f77_esize(s);
    if (t == 1) return off;
    if (t == 4) return hi_emit(HI_SLL, TY_INT, off, f77_iconst(2), 0, NULL);
    if (t == 8) return hi_emit(HI_SLL, TY_INT, off, f77_iconst(3), 0, NULL);
    return hi_emit(HI_MUL, TY_INT, off, f77_iconst(t), 0, NULL);
}

/* An ALLOCATABLE's descriptor, `off` bytes in: always an ADDI of the slot
 * (offset 0 too), the only use of it the guard allows. */
static int f77_desc_at(int s, int off) { return hi_emit(HI_ADDI, HL_ADDR_TY, f77_sval[s], -1, off, NULL); }
static int f77_desc_load(int s, int off) { return hi_emit(HI_LOAD, TY_INT, f77_desc_at(s, off), -1, 0, NULL); }
static int f77_desc_base(int s) { return f77_desc_load(s, 0); }

/* The address of A(idx[0], ..., idx[n-1]), the subscripts INTEGER values
 * already computed: the address arithmetic of f77_subscript_addr, which
 * parses the subscripts and comes here, and of array sections, whose
 * subscripts are the indices of loops the front end generates. */
static int f77_elem_bytes(int s, int off);
static int f77_elem_addr(int s, int *idxs, int n) {
    int off;
    int cstride;      /* constant part of the running stride */
    int vstride;      /* runtime stride value, or -1 while still constant */
    int k;
    int idx;
    int t;
    int byte;
    int e;
    int coff;         /* compile-time part: -sum(lo_k * stride_k) */
    int addr;

    /* A constant lower bound over a CONSTANT stride contributes a
     * compile-time byte offset, accumulated in coff and emitted as one
     * trailing ADDI on the final address -- which BURG folds into each
     * load/store's 12-bit displacement, so Fortran's 1-based (I-1)
     * subtraction costs nothing at run time.  A lower bound over a
     * RUNTIME stride (adjustable dimensions) keeps the subtraction on
     * the index, as before. */
    if (f77_sashape[s]) {
        /* assumed shape: base + sum((i - lo) * stride) elements, the
         * strides the caller's */
        int d;
        if (n != f77_srank[s]) f77_error("wrong number of subscripts");
        off = -1;
        for (k = 0; k < n && k < f77_srank[s]; k++) {
            if (f77_sptr[s]) d = hi_emit(HI_SUB, TY_INT, idxs[k], f77_desc_load(s, 4 + 8 * f77_srank[s] + 4 * k), 0, NULL);
            else d = hi_emit(HI_ADDI, TY_INT, idxs[k], -1, 0 - f77_slo[s][k], NULL);
            d = hi_emit(HI_MUL, TY_INT, d, f77_desc_load(s, 8 + 8 * k), 0, NULL);
            off = off < 0 ? d : hi_emit(HI_ADD, TY_INT, off, d, 0, NULL);
        }
        if (off < 0) off = f77_iconst(0);
        return hi_emit(HI_ADD, HL_ADDR_TY, f77_desc_base(s), f77_elem_bytes(s, off), 0, NULL);
    }
    if (f77_salloc[s]) {
        /* bounds and storage from the descriptor (ALLOCATABLE) */
        int stride;
        int d;
        if (n != f77_srank[s]) f77_error("wrong number of subscripts");
        off = -1;
        stride = -1;
        for (k = 0; k < n && k < f77_srank[s]; k++) {
            d = hi_emit(HI_SUB, TY_INT, idxs[k], f77_desc_load(s, 4 + 8 * k), 0, NULL);
            if (stride >= 0) d = hi_emit(HI_MUL, TY_INT, d, stride, 0, NULL);
            off = off < 0 ? d : hi_emit(HI_ADD, TY_INT, off, d, 0, NULL);
            e = f77_desc_load(s, 8 + 8 * k);
            stride = stride < 0 ? e : hi_emit(HI_MUL, TY_INT, stride, e, 0, NULL);
        }
        if (off < 0) off = f77_iconst(0);
        return hi_emit(HI_ADD, HL_ADDR_TY, f77_desc_base(s), f77_elem_bytes(s, off), 0, NULL);
    }
    off = -1;
    coff = 0;
    cstride = 1;
    vstride = -1;
    for (k = 0; k < n; k++) {
        idx = idxs[k];
        if (k < f77_srank[s]) {
            if (f77_slov[s][k] >= 0)
                idx = hi_emit(HI_SUB, TY_INT, idx, f77_slov[s][k], 0, NULL);
            if (f77_slo[s][k] != 0) {
                if (vstride >= 0)
                    idx = hi_emit(HI_ADDI, TY_INT, idx, -1, 0 - f77_slo[s][k], NULL);
                else
                    coff = coff - f77_slo[s][k] * cstride;
            }
            if (vstride >= 0)
                idx = hi_emit(HI_MUL, TY_INT, idx, vstride, 0, NULL);
            else if (cstride != 1)
                idx = hi_emit(HI_MUL, TY_INT, idx, f77_iconst(cstride), 0, NULL);
            off = (off < 0) ? idx : hi_emit(HI_ADD, TY_INT, off, idx, 0, NULL);

            /* Advance the stride by this dimension's extent.  Once any
             * extent is a run-time value the stride becomes one too;
             * the last dimension's extent is never needed, which is why
             * A(LDA,1) and A(LDA,*) both work. */
            if (f77_sextv[s][k] >= 0) {
                e = f77_sextv[s][k];
                if (vstride >= 0) {
                    vstride = hi_emit(HI_MUL, TY_INT, vstride, e, 0, NULL);
                } else if (cstride == 1) {
                    vstride = e;
                } else {
                    vstride = hi_emit(HI_MUL, TY_INT, e, f77_iconst(cstride), 0, NULL);
                }
            } else if (vstride >= 0) {
                vstride = hi_emit(HI_MUL, TY_INT, vstride,
                                  f77_iconst(f77_sext[s][k]), 0, NULL);
            } else {
                cstride = cstride * f77_sext[s][k];
            }
        }
    }
    if (n != f77_srank[s]) f77_error("wrong number of subscripts");

    if (off < 0) off = f77_iconst(0);
    byte = f77_elem_bytes(s, off);
    addr = hi_emit(HI_ADD, HL_ADDR_TY, f77_sval[s], byte, 0, NULL);
    if (coff != 0 && f77_sty[s] == TY_CHAR && f77_slen[s] < 0) {
        /* assumed-length elements: the offset is a run-time product */
        t = hi_emit(HI_MUL, TY_INT, f77_iconst(coff), f77_slenv[s], 0, NULL);
        addr = hi_emit(HI_ADD, HL_ADDR_TY, addr, t, 0, NULL);
    } else if (coff != 0) {
        int cb;
        cb = coff * f77_esize(s);
        if (cb >= -2048 && cb <= 2047)
            addr = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, cb, NULL);
        else
            addr = hi_emit(HI_ADD, HL_ADDR_TY, addr, f77_iconst(cb), 0, NULL);
    }
    return addr;
}

static int f77_subscript_addr(int s) {
    int idxs[F77_MAX_RANK + 1];
    int n;
    int idx;
    n = 0;
    for (;;) {
        idx = f77_expr();
        idx = f77_cvt(idx, &ex_hi, ex_ty, TY_INT);
        if (n <= F77_MAX_RANK) idxs[n] = idx;
        n = n + 1;
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
    if (lx_t != T_RP) { f77_error("expected ) after subscripts"); }
    else f77_tok();
    if (n > F77_MAX_RANK) { f77_error("wrong number of subscripts"); n = F77_MAX_RANK; }
    return f77_elem_addr(s, idxs, n);
}

/* A static local's loads may hoist only if nothing but this unit's own
 * stores could change it: not in an EQUIVALENCE (it could change under
 * the other name), and not in a unit with ENTRY points (each compiles
 * part of the parent's text against the same storage). */
static int f77_ldro_local_ok(int s) {
    int q;
    if (f77_scom[s]) return 0;
    for (q = 0; q < f77_eq_n; q++)
        if (f77_eq_sa[q] == s || f77_eq_sb[q] == s) return 0;
    if (f77_unit_entries) return 0;
    return 1;
}

/* Load a scalar symbol.  When it has a paired hi slot, both halves are
 * direct loads of promotable allocas -- no address arithmetic, so
 * mem2reg can keep the whole double in registers. */
static int f77_load_sym(int s) {
    int v;
    ex_ty = f77_sty[s];
    ex_log = f77_slog[s];
    if (f77_shi[s] >= 0) {
        int wty;
        wty = f77_sty[s] == TY_CPLX ? TY_FLOAT : TY_INT;
        v = hi_emit(HI_LOAD, wty, f77_sval[s], -1, 0, NULL);
        ex_hi = hi_emit(HI_LOAD, wty, f77_shi[s], -1, 0, NULL);
        return v;
    }
    v = f77_load_at(f77_sval[s], f77_mty(s));
    /* A scalar dummy's load is read-only (F77 15.9.3.6), and so is a
     * local scalar's in static storage (SAVE, or DATA's initial value)
     * outside COMMON: only this unit can reach it, so if
     * the unit never stores it its value cannot change -- LEN in
     * INTEGER LEN/30000/, reloaded on every pass of a loop.  Retracted
     * at unit end (f77_ldro_finalize) for a stored, equivalenced or
     * ENTRY-shared one. */
    if (f77_srank[s] == 0 && f77_sty[s] != TY_CHAR &&
        (f77_sarg[s] || (f77_ssaved[s] && !f77_scom[s]))) {
        f77_ldro_note(v, s);
        if (f77_sty[s] == TY_DOUBLE && ex_hi >= 0) f77_ldro_note(ex_hi, s);
    }
    return v;
}

static void f77_store_sym_val(int s, int v, int vty, int vhi) {
    f77_sstored[s] = 1;
    if (f77_shi[s] >= 0) {
        int wty;
        wty = f77_sty[s] == TY_CPLX ? TY_FLOAT : TY_INT;
        v = f77_cvt(v, &vhi, vty, f77_sty[s]);
        hi_emit(HI_STORE, wty, f77_sval[s], v, 0, NULL);
        hi_emit(HI_STORE, wty, f77_shi[s], vhi, 0, NULL);
        return;
    }
    f77_store_at(f77_sval[s], f77_mty(s), v, vty, vhi);
}

/* fort370: a value stored to an INTEGER*2 is cut to 16 bits and sign
 * extended, as STH and then LH make it, so that one kept in a register
 * reads back as memory would (FORTRAN H: K = 40000 is -25536).  A
 * LOGICAL*1 value is 0 or 1 already. */
static int f77_narrow(int v, int ty) {
    if (ty != TY_SHORT) return v;
    if (h_kind[v] == HI_ICONST)
        return f77_iconst(((h_val[v] & 0xFFFF) ^ 0x8000) - 0x8000);
    v = hi_emit(HI_SLL, TY_INT, v, f77_iconst(16), 0, NULL);
    return hi_emit(HI_SRA, TY_INT, v, f77_iconst(16), 0, NULL);
}

/* fort370: the type a symbol is loaded and stored as -- its own, or
 * for INTEGER*2 a halfword and for LOGICAL*1 an unsigned byte (issue
 * 10).  f77_load_at and f77_store_at take these and give and take
 * TY_INT values. */
#define F77_TY_BYTE (TY_CHAR | TY_UNSIGNED)
static int f77_mty(int s) {
    if (f77_snar[s] == 2) return TY_SHORT;
    if (f77_snar[s] == 1) return F77_TY_BYTE;
    return f77_sty[s];
}

/* The last INTEGER*2 or LOGICAL*1 load and its memory type: an
 * unformatted WRITE whose item is that very value writes 2 or 1 bytes. */
static int f77_nar_ld = -1;
static int f77_nar_ty;

/* ... and a FUNCTION's result of those types (nar, as f77_snar) stands
 * as one: no load gave it, and spliced into its caller it is a load. */
static void f77_nar_note(int v, int nar) {
    if (!nar) return;
    f77_nar_ld = v;
    f77_nar_ty = nar == 2 ? TY_SHORT : F77_TY_BYTE;
}

/* Load a value of type `ty` from `addr`, setting ex_ty/ex_hi. */
static int f77_load_at(int addr, int ty) {
    int v;
    if (ty == TY_SHORT || ty == F77_TY_BYTE) {
        ex_ty = TY_INT;
        f77_nar_ld = hi_emit(HI_LOAD, ty, addr, -1, 0, NULL);
        f77_nar_ty = ty;
        return f77_nar_ld;
    }
    ex_ty = ty;
    if (ty == TY_DCPLX) {
        /* A COMPLEX*16 value is its address -- as an alias, which the
         * guard marks: the variable's own address instruction is also
         * what a by-reference actual passes, legitimately. */
        ex_hi = -1;
        return f77_dcx_mark(hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 0, NULL));
    }
    if (f77_ispair(ty)) {
        int a4;
        int wty;
        wty = ty == TY_CPLX ? TY_FLOAT : TY_INT;
        v = hi_emit(HI_LOAD, wty, addr, -1, 0, NULL);
        a4 = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 4, NULL);
        ex_hi = hi_emit(HI_LOAD, wty, a4, -1, 0, NULL);
        return v;
    }
    return hi_emit(HI_LOAD, ty, addr, -1, 0, NULL);
}

/* Store `v` (hi word `vhi`) of type `vty` to `addr` as type `ty`. */
static void f77_store_at(int addr, int ty, int v, int vty, int vhi) {
    if (ty == TY_SHORT || ty == F77_TY_BYTE) {
        v = f77_cvt(v, &vhi, vty, TY_INT);
        v = f77_narrow(v, ty);
        hi_emit(HI_STORE, ty, addr, v, 0, NULL);
        return;
    }
    v = f77_cvt(v, &vhi, vty, ty);
    if (ty == TY_DCPLX) {
        f77_dcx_copy(addr, v);
        return;
    }
    if (f77_ispair(ty)) {
        int a4;
        int wty;
        wty = ty == TY_CPLX ? TY_FLOAT : TY_INT;
        hi_emit(HI_STORE, wty, addr, v, 0, NULL);
        a4 = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 4, NULL);
        hi_emit(HI_STORE, wty, a4, vhi, 0, NULL);
        return;
    }
    hi_emit(HI_STORE, ty, addr, v, 0, NULL);
}

/* --- intrinsic functions --------------------------------------------- */

/* Branchless select: cond ? a : b, via  b ^ ((a^b) & -cond).
 * SLOW-32 has no conditional move, and a branch inside an expression
 * would mean splitting the current block mid-expression, so the mask
 * form is both simpler here and better code. */
static int f77_select(int cond, int a, int b) {
    int m;
    int x;
    m = hi_emit(HI_NEG, TY_INT, cond, -1, 0, NULL);
    x = hi_emit(HI_XOR, TY_INT, a, b, 0, NULL);
    x = hi_emit(HI_AND, TY_INT, x, m, 0, NULL);
    return hi_emit(HI_XOR, TY_INT, b, x, 0, NULL);
}

#define IN_NONE   0
#define IN_ABS    1
#define IN_MAX    2
#define IN_MIN    3
#define IN_MOD    4
#define IN_INT    5
#define IN_REAL   6
#define IN_DBLE   7
#define IN_SQRT   8
#define IN_SIGN   9
#define IN_MAX1   10   /* real args, integer result */
#define IN_MIN1   11
#define IN_AMAX0  12   /* integer args, real result */
#define IN_AMIN0  13
/* Transcendentals: contiguous ids, range-tested in the lowering. */
#define IN_SIN    14
#define IN_COS    15
#define IN_TAN    16
#define IN_ASIN   17
#define IN_ACOS   18
#define IN_ATAN   19
#define IN_ATAN2  20
#define IN_EXP    21
#define IN_LOG    22
#define IN_LOG10  23
#define IN_SINH   24
#define IN_COSH   25
#define IN_TANH   26
#define IN_AINT   27   /* truncation: AINT/DINT */
#define IN_ANINT  28   /* nearest whole number: ANINT/DNINT */
#define IN_NINT   29   /* nearest integer: NINT/IDNINT */
#define IN_DIM    30   /* positive difference: DIM/IDIM/DDIM */
#define IN_DPROD  31   /* double product of two reals */
#define IN_LEN    32   /* CHARACTER intrinsics */
#define IN_ICHAR  33
#define IN_CHAR   34
#define IN_INDEX  35
#define IN_LGE    36
#define IN_LGT    37
#define IN_LLE    38
#define IN_LLT    39
#define IN_AIMAG  40   /* COMPLEX intrinsics */
#define IN_CMPLX  41
#define IN_CONJG  42
#define IN_DCMPLX 54   /* COMPLEX*16 constructor (DCMPLX) */
#define IN_CEILING 55  /* Fortran 90: CEILING, FLOOR, EXPONENT */
#define IN_FLOOR   56
#define IN_EXPONENT 57
#define IN_MAXLOC  58  /* Fortran 90 reductions of a rank-1 array */
#define IN_MINLOC  59
#define IN_MAXVAL  60
#define IN_MINVAL  61
#define IN_ALLOCATED 62
#define IN_TRANSFER 63    /* an actual argument only (f77_transfer_actual) */
#define IN_TRIM     64    /* Fortran 90 CHARACTER: TRIM, LEN_TRIM */
#define IN_LEN_TRIM 65
#define IN_INQUIRY  66    /* HUGE TINY EPSILON KIND DIGITS ...: f77_inquiry */
#define IN_SUM      67    /* Fortran 90 reductions of an array expression (f77_reduce) */
#define IN_PRODUCT  68
#define IN_COUNT    69
#define IN_ANY      70
#define IN_ALL      71
#define IN_DOTP     72    /* DOT_PRODUCT */
#define IN_SIZE     73    /* Fortran 90 array inquiry (f77_arr_inquiry) */
#define IN_LBOUND   74
#define IN_UBOUND   75
#define IN_MERGE    76    /* Fortran 90, elemental */
#define IN_PRESENT  77    /* Fortran 90: an OPTIONAL dummy's actual is there */
#define IN_ADJUSTL  78    /* Fortran 90 CHARACTER, elemental */
#define IN_ADJUSTR  79
#define IN_SCAN     80
#define IN_VERIFY   81
#define IN_REPEAT   82    /* Fortran 90 CHARACTER, its arguments scalars */
#define IN_MODULO   83    /* Fortran 90 numeric, elemental (the runtime's) */
#define IN_FRACTION 84
#define IN_SETEXP   85
#define IN_SCALE    86
#define IN_NEAREST  87
#define IN_SPACING  88
#define IN_RRSPACING 89
#define IN_LOGICAL  90
/* MIL-STD-1753's bit functions, in line (its 2.6 hopes so) */
#define IN_IAND   44
#define IN_IOR    45
#define IN_IEOR   46
#define IN_NOT    47
#define IN_ISHFT  48
#define IN_ISHFTC 49
#define IN_IBITS  50
#define IN_BTEST  51
#define IN_IBSET  52
#define IN_IBCLR  53

/* The rightmost len bits, 0 <= len <= 32: SRL(-1, 32-len), with no
 * shift of 32 (which the hardware takes as one of 0). */
static int f77_bitmask(int len) {
    int t;
    int c;
    int m;
    c = f77_iconst(32);
    t = hi_emit(HI_SUB, TY_INT, c, len, 0, NULL);
    c = f77_iconst(-1);
    m = hi_emit(HI_SRL, TY_INT, c, t, 0, NULL);
    c = f77_iconst(0);
    t = hi_emit(HI_SEQ, TY_INT, len, c, 0, NULL);
    return f77_select(t, c, m);
}

/* The bit functions of MIL-STD-1753 2.6 on their arguments' values v:
 * bit 0 is the rightmost.  A shift count, bit position or length out
 * of the standard's range gives whatever the shifts give.  One emit a
 * statement: C leaves the order of a call's arguments open, and the
 * instructions' order must not depend on the host's compiler. */
static int f77_bits(int in, int *v) {
    int m;
    int t;
    int k;
    int c;
    if (in == IN_IAND) return hi_emit(HI_AND, TY_INT, v[0], v[1], 0, NULL);
    if (in == IN_IOR) return hi_emit(HI_OR, TY_INT, v[0], v[1], 0, NULL);
    if (in == IN_IEOR) return hi_emit(HI_XOR, TY_INT, v[0], v[1], 0, NULL);
    if (in == IN_NOT) return hi_emit(HI_BNOT, TY_INT, v[0], -1, 0, NULL);
    if (in == IN_ISHFT) {
        k = v[1];
        if (h_kind[k] == HI_ICONST) {
            if (h_val[k] >= 32 || h_val[k] <= -32) return f77_iconst(0);
            if (h_val[k] >= 0) return hi_emit(HI_SLL, TY_INT, v[0], k, 0, NULL);
            c = f77_iconst(-h_val[k]);
            return hi_emit(HI_SRL, TY_INT, v[0], c, 0, NULL);
        }
        m = hi_emit(HI_SLL, TY_INT, v[0], k, 0, NULL);
        c = hi_emit(HI_NEG, TY_INT, k, -1, 0, NULL);
        t = hi_emit(HI_SRL, TY_INT, v[0], c, 0, NULL);
        c = f77_iconst(0);
        c = hi_emit(HI_SGE, TY_INT, k, c, 0, NULL);
        m = f77_select(c, m, t);
        /* a shift of 32 either way is all zeros (|SHIFT| <= 32) */
        c = f77_iconst(32);
        t = hi_emit(HI_SGE, TY_INT, k, c, 0, NULL);
        c = f77_iconst(0);
        m = f77_select(t, c, m);
        c = f77_iconst(-32);
        t = hi_emit(HI_SLE, TY_INT, k, c, 0, NULL);
        c = f77_iconst(0);
        return f77_select(t, c, m);
    }
    if (in == IN_ISHFTC) {
        /* the rightmost ic bits rotated left k places, k taken into
         * 0..ic-1; the rest of the word as it was */
        int ic;
        int w;
        int r;
        ic = v[2];
        m = f77_bitmask(ic);
        c = f77_iconst(0);
        c = hi_emit(HI_SLT, TY_INT, v[1], c, 0, NULL);
        t = hi_emit(HI_ADD, TY_INT, v[1], ic, 0, NULL);
        k = f77_select(c, t, v[1]);
        c = hi_emit(HI_SEQ, TY_INT, k, ic, 0, NULL);
        t = f77_iconst(0);
        k = f77_select(c, t, k);
        w = hi_emit(HI_AND, TY_INT, v[0], m, 0, NULL);
        r = hi_emit(HI_SLL, TY_INT, w, k, 0, NULL);
        c = hi_emit(HI_SUB, TY_INT, ic, k, 0, NULL);
        t = hi_emit(HI_SRL, TY_INT, w, c, 0, NULL);
        r = hi_emit(HI_OR, TY_INT, r, t, 0, NULL);
        c = f77_iconst(0);
        c = hi_emit(HI_SEQ, TY_INT, k, c, 0, NULL);
        r = f77_select(c, w, r);
        r = hi_emit(HI_AND, TY_INT, r, m, 0, NULL);
        c = hi_emit(HI_BNOT, TY_INT, m, -1, 0, NULL);
        t = hi_emit(HI_AND, TY_INT, v[0], c, 0, NULL);
        return hi_emit(HI_OR, TY_INT, t, r, 0, NULL);
    }
    if (in == IN_IBITS) {
        t = hi_emit(HI_SRL, TY_INT, v[0], v[1], 0, NULL);
        m = f77_bitmask(v[2]);
        return hi_emit(HI_AND, TY_INT, t, m, 0, NULL);
    }
    if (in == IN_BTEST) {
        ex_log = 1;
        t = hi_emit(HI_SRL, TY_INT, v[0], v[1], 0, NULL);
        c = f77_iconst(1);
        return hi_emit(HI_AND, TY_INT, t, c, 0, NULL);
    }
    c = f77_iconst(1);
    t = hi_emit(HI_SLL, TY_INT, c, v[1], 0, NULL);
    if (in == IN_IBSET) return hi_emit(HI_OR, TY_INT, v[0], t, 0, NULL);
    t = hi_emit(HI_BNOT, TY_INT, t, -1, 0, NULL);
    return hi_emit(HI_AND, TY_INT, v[0], t, 0, NULL);
}

/* F77 intrinsic names are type-decorated (ABS/IABS/DABS, MAX0/AMAX1/
 * DMAX1); the operation is the same and the operand types decide the
 * lowering, so the decorations all fold onto one id here. */
static int f77_intrinsic(char *nm) {
    if (strcmp(nm, "ABS") == 0 || strcmp(nm, "IABS") == 0 ||
        strcmp(nm, "DABS") == 0) return IN_ABS;
    if (strcmp(nm, "MAX") == 0 || strcmp(nm, "MAX0") == 0 ||
        strcmp(nm, "AMAX1") == 0 || strcmp(nm, "DMAX1") == 0) return IN_MAX;
    if (strcmp(nm, "MAX1") == 0) return IN_MAX1;
    if (strcmp(nm, "AMAX0") == 0) return IN_AMAX0;
    if (strcmp(nm, "MIN") == 0 || strcmp(nm, "MIN0") == 0 ||
        strcmp(nm, "AMIN1") == 0 || strcmp(nm, "DMIN1") == 0) return IN_MIN;
    if (strcmp(nm, "MIN1") == 0) return IN_MIN1;
    if (strcmp(nm, "AMIN0") == 0) return IN_AMIN0;
    if (strcmp(nm, "MOD") == 0 || strcmp(nm, "AMOD") == 0 ||
        strcmp(nm, "DMOD") == 0) return IN_MOD;
    if (strcmp(nm, "INT") == 0 || strcmp(nm, "IDINT") == 0 ||
        strcmp(nm, "IFIX") == 0) return IN_INT;
    if (strcmp(nm, "REAL") == 0 || strcmp(nm, "FLOAT") == 0 ||
        strcmp(nm, "SNGL") == 0) return IN_REAL;
    if (strcmp(nm, "DBLE") == 0 || strcmp(nm, "DFLOAT") == 0) return IN_DBLE;
    if (strcmp(nm, "SQRT") == 0 || strcmp(nm, "DSQRT") == 0) return IN_SQRT;
    if (strcmp(nm, "SIGN") == 0 || strcmp(nm, "ISIGN") == 0 ||
        strcmp(nm, "DSIGN") == 0) return IN_SIGN;
    if (strcmp(nm, "SIN") == 0 || strcmp(nm, "DSIN") == 0) return IN_SIN;
    if (strcmp(nm, "COS") == 0 || strcmp(nm, "DCOS") == 0) return IN_COS;
    if (strcmp(nm, "TAN") == 0 || strcmp(nm, "DTAN") == 0) return IN_TAN;
    if (strcmp(nm, "ASIN") == 0 || strcmp(nm, "DASIN") == 0) return IN_ASIN;
    if (strcmp(nm, "ACOS") == 0 || strcmp(nm, "DACOS") == 0) return IN_ACOS;
    if (strcmp(nm, "ATAN") == 0 || strcmp(nm, "DATAN") == 0) return IN_ATAN;
    if (strcmp(nm, "ATAN2") == 0 || strcmp(nm, "DATAN2") == 0) return IN_ATAN2;
    if (strcmp(nm, "EXP") == 0 || strcmp(nm, "DEXP") == 0) return IN_EXP;
    if (strcmp(nm, "LOG") == 0 || strcmp(nm, "ALOG") == 0 ||
        strcmp(nm, "DLOG") == 0) return IN_LOG;
    if (strcmp(nm, "LOG10") == 0 || strcmp(nm, "ALOG10") == 0 ||
        strcmp(nm, "DLOG10") == 0) return IN_LOG10;
    if (strcmp(nm, "SINH") == 0 || strcmp(nm, "DSINH") == 0) return IN_SINH;
    if (strcmp(nm, "COSH") == 0 || strcmp(nm, "DCOSH") == 0) return IN_COSH;
    if (strcmp(nm, "TANH") == 0 || strcmp(nm, "DTANH") == 0) return IN_TANH;
    if (strcmp(nm, "AINT") == 0 || strcmp(nm, "DINT") == 0) return IN_AINT;
    if (strcmp(nm, "ANINT") == 0 || strcmp(nm, "DNINT") == 0) return IN_ANINT;
    if (strcmp(nm, "NINT") == 0 || strcmp(nm, "IDNINT") == 0) return IN_NINT;
    if (strcmp(nm, "CEILING") == 0) return IN_CEILING;
    if (strcmp(nm, "FLOOR") == 0) return IN_FLOOR;
    if (strcmp(nm, "EXPONENT") == 0) return IN_EXPONENT;
    if (strcmp(nm, "MODULO") == 0) return IN_MODULO;
    if (strcmp(nm, "FRACTION") == 0) return IN_FRACTION;
    if (strcmp(nm, "SET_EXPONENT") == 0) return IN_SETEXP;
    if (strcmp(nm, "SCALE") == 0) return IN_SCALE;
    if (strcmp(nm, "NEAREST") == 0) return IN_NEAREST;
    if (strcmp(nm, "SPACING") == 0) return IN_SPACING;
    if (strcmp(nm, "RRSPACING") == 0) return IN_RRSPACING;
    if (strcmp(nm, "LOGICAL") == 0) return IN_LOGICAL;
    if (strcmp(nm, "MAXLOC") == 0) return IN_MAXLOC;
    if (strcmp(nm, "MINLOC") == 0) return IN_MINLOC;
    if (strcmp(nm, "MAXVAL") == 0) return IN_MAXVAL;
    if (strcmp(nm, "MINVAL") == 0) return IN_MINVAL;
    if (strcmp(nm, "SUM") == 0) return IN_SUM;
    if (strcmp(nm, "PRODUCT") == 0) return IN_PRODUCT;
    if (strcmp(nm, "COUNT") == 0) return IN_COUNT;
    if (strcmp(nm, "ANY") == 0) return IN_ANY;
    if (strcmp(nm, "ALL") == 0) return IN_ALL;
    if (strcmp(nm, "DOT_PRODUCT") == 0) return IN_DOTP;
    if (strcmp(nm, "SIZE") == 0) return IN_SIZE;
    if (strcmp(nm, "LBOUND") == 0) return IN_LBOUND;
    if (strcmp(nm, "UBOUND") == 0) return IN_UBOUND;
    if (strcmp(nm, "MERGE") == 0) return IN_MERGE;
    if (strcmp(nm, "ALLOCATED") == 0) return IN_ALLOCATED;
    if (strcmp(nm, "PRESENT") == 0) return IN_PRESENT;
    if (strcmp(nm, "TRANSFER") == 0) return IN_TRANSFER;
    if (strcmp(nm, "TRIM") == 0) return IN_TRIM;
    if (f77_is_inquiry(nm)) return IN_INQUIRY;
    if (strcmp(nm, "LEN_TRIM") == 0) return IN_LEN_TRIM;
    if (strcmp(nm, "DIM") == 0 || strcmp(nm, "IDIM") == 0 ||
        strcmp(nm, "DDIM") == 0) return IN_DIM;
    if (strcmp(nm, "DPROD") == 0) return IN_DPROD;
    if (strcmp(nm, "LEN") == 0) return IN_LEN;
    if (strcmp(nm, "ICHAR") == 0 || strcmp(nm, "IACHAR") == 0) return IN_ICHAR;    /* ASCII, as these are */
    if (strcmp(nm, "CHAR") == 0 || strcmp(nm, "ACHAR") == 0) return IN_CHAR;
    if (strcmp(nm, "ADJUSTL") == 0) return IN_ADJUSTL;
    if (strcmp(nm, "ADJUSTR") == 0) return IN_ADJUSTR;
    if (strcmp(nm, "SCAN") == 0) return IN_SCAN;
    if (strcmp(nm, "VERIFY") == 0) return IN_VERIFY;
    if (strcmp(nm, "REPEAT") == 0) return IN_REPEAT;
    if (strcmp(nm, "INDEX") == 0) return IN_INDEX;
    if (strcmp(nm, "LGE") == 0) return IN_LGE;
    if (strcmp(nm, "LGT") == 0) return IN_LGT;
    if (strcmp(nm, "LLE") == 0) return IN_LLE;
    if (strcmp(nm, "LLT") == 0) return IN_LLT;
    if (strcmp(nm, "AIMAG") == 0) return IN_AIMAG;
    if (strcmp(nm, "CMPLX") == 0) return IN_CMPLX;
    if (strcmp(nm, "CONJG") == 0) return IN_CONJG;
    /* COMPLEX*16, by IBM's and gfortran's names: DREAL is DBLE of one */
    if (strcmp(nm, "DCMPLX") == 0) return IN_DCMPLX;
    if (strcmp(nm, "DIMAG") == 0) return IN_AIMAG;
    if (strcmp(nm, "DCONJG") == 0) return IN_CONJG;
    if (strcmp(nm, "DREAL") == 0) return IN_DBLE;
    if (strcmp(nm, "CDABS") == 0 || strcmp(nm, "ZABS") == 0) return IN_ABS;
    if (strcmp(nm, "CABS") == 0) return IN_ABS;
    if (strcmp(nm, "CSQRT") == 0) return IN_SQRT;
    if (strcmp(nm, "CEXP") == 0) return IN_EXP;
    if (strcmp(nm, "CLOG") == 0) return IN_LOG;
    if (strcmp(nm, "CSIN") == 0) return IN_SIN;
    if (strcmp(nm, "CCOS") == 0) return IN_COS;
    /* COMPLEX*16, by IBM's (CD) and gfortran's (Z) names */
    if (strcmp(nm, "CDSQRT") == 0 || strcmp(nm, "ZSQRT") == 0) return IN_SQRT;
    if (strcmp(nm, "CDEXP") == 0 || strcmp(nm, "ZEXP") == 0) return IN_EXP;
    if (strcmp(nm, "CDLOG") == 0 || strcmp(nm, "ZLOG") == 0) return IN_LOG;
    if (strcmp(nm, "CDSIN") == 0 || strcmp(nm, "ZSIN") == 0) return IN_SIN;
    if (strcmp(nm, "CDCOS") == 0 || strcmp(nm, "ZCOS") == 0) return IN_COS;
    if (strcmp(nm, "IAND") == 0) return IN_IAND;
    if (strcmp(nm, "IOR") == 0) return IN_IOR;
    if (strcmp(nm, "IEOR") == 0) return IN_IEOR;
    if (strcmp(nm, "NOT") == 0) return IN_NOT;
    if (strcmp(nm, "ISHFT") == 0) return IN_ISHFT;
    if (strcmp(nm, "ISHFTC") == 0) return IN_ISHFTC;
    if (strcmp(nm, "IBITS") == 0) return IN_IBITS;
    if (strcmp(nm, "BTEST") == 0) return IN_BTEST;
    if (strcmp(nm, "IBSET") == 0) return IN_IBSET;
    if (strcmp(nm, "IBCLR") == 0) return IN_IBCLR;
    return IN_NONE;
}

/* The libm name for a transcendental, by result width. */
static char *f77_tr_name(int in, int dbl) {
    if (in == IN_SIN)   return dbl ? "sin"   : "sinf";
    if (in == IN_COS)   return dbl ? "cos"   : "cosf";
    if (in == IN_TAN)   return dbl ? "tan"   : "tanf";
    if (in == IN_ASIN)  return dbl ? "asin"  : "asinf";
    if (in == IN_ACOS)  return dbl ? "acos"  : "acosf";
    if (in == IN_ATAN)  return dbl ? "atan"  : "atanf";
    if (in == IN_ATAN2) return dbl ? "atan2" : "atan2f";
    if (in == IN_EXP)   return dbl ? "exp"   : "expf";
    if (in == IN_LOG)   return dbl ? "log"   : "logf";
    if (in == IN_LOG10) return dbl ? "log10" : "log10f";
    if (in == IN_SINH)  return dbl ? "sinh"  : "sinhf";
    if (in == IN_COSH)  return dbl ? "cosh"  : "coshf";
    return dbl ? "tanh" : "tanhf";
}

/* |x|: for FP just clear the sign bit; for an integer use the standard
 * branchless (x ^ (x>>31)) - (x>>31). */
static int f77_abs(int v, int ty, int *hi) {
    int m;
    if (ty == TY_DOUBLE) {
        *hi = hi_emit(HI_AND, TY_INT, *hi, f77_iconst(0x7fffffff), 0, NULL);
        return v;
    }
    if (ty == TY_FLOAT)
        return hi_emit(HI_AND, TY_FLOAT, v, f77_iconst(0x7fffffff), 0, NULL);
    m = hi_emit(HI_SRA, TY_INT, v, f77_iconst(31), 0, NULL);
    v = hi_emit(HI_XOR, TY_INT, v, m, 0, NULL);
    return hi_emit(HI_SUB, TY_INT, v, m, 0, NULL);
}

/* max/min of two already-balanced operands. */
static int f77_minmax(int want_max, int a, int ahi, int b, int bhi,
                      int ty, int *rhi) {
    int c;
    if (ty == TY_DOUBLE) {
        c = want_max ? f77_fp64_call2("__fp64_lt", b, bhi, a, ahi, NULL)
                     : f77_fp64_call2("__fp64_lt", a, ahi, b, bhi, NULL);
        *rhi = f77_select(c, ahi, bhi);
        return f77_select(c, a, b);
    }
    if (ty == TY_FLOAT)
        c = want_max ? hi_emit(HI_FLT, TY_INT, b, a, 0, NULL)
                     : hi_emit(HI_FLT, TY_INT, a, b, 0, NULL);
    else
        c = want_max ? hi_emit(HI_SGT, TY_INT, a, b, 0, NULL)
                     : hi_emit(HI_SLT, TY_INT, a, b, 0, NULL);
    return f77_select(c, a, b);
}

static int f77_stf_find(char *nm);
static int f77_stf_expand(int si);
static int f77_sym_find(char *nm);
static int f77_csym_find(char *nm);
static int f77_sym_decl(char *nm);
static void f77_opt_note(int s);
static int f77_ptr_note(int s);
static int f77_is_ptrassign(void);
static int f77_associated(void);
static void f77_stmt_ptrassign(void);
static int f77_ptr_object(void);
static void f77_ptr_assign_rhs(int ps);
static int f77_ptr_slot(int ps);
static char f77_td_name[F77_MAX_NAME];
static int f77_cintrinsic_int(void);
static void f77_host_table(void);
static int f77_host_extra(int v);
/* Is nm a variable this unit has by host association? */
static int f77_assoc_var(char *nm) {
    int s;
    s = f77_sym_find(nm);
    return s >= 0 && f77_sassoc[s] && !f77_sexternal[s] && f77_sme[s] < 0 && !f77_sparam[s];
}
static int f77_hslot_of[F77_MAX_SYM];
static void f77_vis_note(char *nm, int priv);
static void f77_hide_assoc(char *nm);

/* A call to a runtime routine taking `n` word arguments, result in r1. */
static int f77_call_i(char *name, int n, int *args) {
    int cb;
    int r;
    int i;
    cb = h_ncarg;
    for (i = 0; i < n; i++) {
        f77_carg(args[i], 0);
    }
    r = hi_emit(HI_CALL, TY_INT, -1, -1, n, name);
    h_cbase[r] = cb; f77_dtf_after(r);
    return r;
}

/* A frame temporary of `len` bytes for a CHARACTER value. */
static int f77_char_temp(int len) {
    int tmp;
    f77_frame = f77_frame + ((len + 3) & ~3);
    tmp = hi_emit(HI_ALLOCA, TY_CHAR, -1, -1, 0 - f77_frame, NULL);
    f77_alloca_add(tmp, 0 - f77_frame);
    return tmp;
}

/* dst(1:dlen) = src(1:slen), blank-padded or truncated. */
static void f77_char_assign(int dst, int dlen, int src, int slen) {
    int args[4];
    args[0] = dst; args[1] = dlen; args[2] = src; args[3] = slen;
    f77_call_i("f77_strcpy", 4, args);
}

/* Substring (e1:e2) of a value at `base` with length `lenv` (constant
 * `clen`, or -1).  The scanner is on the opening parenthesis.  Sets
 * ex_len/ex_clen. */
static int f77_substr_off(int lenv, int clen);
static int f77_substring(int base, int lenv, int clen) {
    int t;
    t = f77_substr_off(lenv, clen);
    if (t < 0) return base;
    return hi_emit(HI_ADD, HL_ADDR_TY, base, t, 0, NULL);
}

/* The substring's offset from its string, e1 - 1, the scanner on its
 * '(' (f77_substring's parse); ex_len/ex_clen as there.  -1 on error. */
static int f77_substr_off(int lenv, int clen) {
    int e1; int e2; int c1; int c2; int k1; int k2; int t;
    f77_tok();
    e1 = -1; e2 = -1; c1 = 1; c2 = clen; k1 = 1; k2 = clen >= 0;
    if (lx_t != T_COLON) {
        e1 = f77_expr(); e1 = f77_cvt(e1, &ex_hi, ex_ty, TY_INT);
        k1 = h_kind[e1] == HI_ICONST;
        c1 = k1 ? h_val[e1] : -2;
    }
    if (lx_t != T_COLON) { f77_error("expected : in substring"); return -1; }
    f77_tok();
    if (lx_t != T_RP) {
        e2 = f77_expr(); e2 = f77_cvt(e2, &ex_hi, ex_ty, TY_INT);
        k2 = h_kind[e2] == HI_ICONST;
        c2 = k2 ? h_val[e2] : -2;
    }
    if (lx_t != T_RP) { f77_error("expected ) after substring"); return -1; }
    f77_tok();
    /* (e1:e2) needs 1 <= e1 <= e2 <= the length (F77 5.7.1), or
     * e1 > e2, a substring of no characters wherever it is (F90 6.1.1:
     * WORD(3:2)); bounds that are constants are checked here, the rest
     * are not checked. */
    if (!(k1 && k2 && c1 > c2) &&
        ((k1 && (c1 < 1 || (clen >= 0 && c1 > clen)))
         || (k2 && (c2 < 1 || (clen >= 0 && c2 > clen))))) {
        f77_error("substring outside its string");
        c1 = 1; c2 = 1;
    }
    if (k1 && k2 && c1 > c2) { c1 = 1; c2 = 0; }
    if (e1 < 0) e1 = f77_iconst(1);
    if (e2 < 0) e2 = lenv;
    {
        int off;
        off = hi_emit(HI_ADDI, TY_INT, e1, -1, -1, NULL);
        t = hi_emit(HI_SUB, TY_INT, e2, e1, 0, NULL);
        ex_len = hi_emit(HI_ADDI, TY_INT, t, -1, 1, NULL);
        /* and no fewer than none: a run-time e1 past e2 */
        ex_len = f77_select(hi_emit(HI_SLT, TY_INT, ex_len, f77_iconst(0), 0, NULL), f77_iconst(0), ex_len);
        ex_clen = (c1 >= 0 && c2 >= 0) ? c2 - c1 + 1 : -1;
        if (ex_clen >= 0) ex_len = f77_iconst(ex_clen);
        ex_ty = TY_CHAR;
        ex_hi = -1;
        return off;
    }
}

/* Does the parenthesised group the scanner is on contain a top-level
 * colon?  That is what tells C(1:3) (a substring) from F(1) (a call to
 * an external CHARACTER function). */
static int f77_paren_has_colon_at(int i);
static int f77_paren_has_colon(void) { return f77_paren_has_colon_at((int)(lx_rts - lx_stmt)); }
/* Is there a ':' at the top level of the parentheses opening at text offset i? */
/* Is the text at offset i, up to the ',' or ')' ending a subscript, a
 * vector subscript: a rank-1 INTEGER array's name, or a section of one? */
static int f77_paren_has_colon_at(int i);
static int f77_text_is_vecsub(int i) {
    char nm[F77_MAX_NAME]; int k; int s;
    k = 0;
    while (i < lx_stmt_len && (lx_isalpha(lx_stmt[i]) || lx_isdigit(lx_stmt[i]) || lx_stmt[i] == '_')) { if (k < F77_MAX_NAME - 1) nm[k++] = lx_stmt[i]; i++; }
    nm[k] = 0;
    if (k == 0 || !lx_isalpha(nm[0])) return 0;
    s = f77_sym_find(nm);
    if (s < 0 || f77_srank[s] != 1 || f77_sty[s] != TY_INT || f77_slog[s] || f77_sparam[s] || f77_sexternal[s]) return 0;
    if (i < lx_stmt_len && lx_stmt[i] == '(') {
        if (!f77_paren_has_colon_at(i)) return 0;
        i = f77_match_paren(i);
    }
    return i < lx_stmt_len && (lx_stmt[i] == ',' || lx_stmt[i] == ')');
}
/* Has the subscript list opening at text offset i a vector subscript? */
static int f77_paren_has_vecsub_at(int i) {
    int depth;
    if (i < 0 || i >= lx_stmt_len || lx_stmt[i] != '(') return 0;
    depth = 0;
    while (i < lx_stmt_len) {
        if (lx_stmt[i] == '\'') { i = i + 1; while (i < lx_stmt_len && lx_stmt[i] != '\'') i = i + 1; }
        else if (lx_stmt[i] == '(') { depth = depth + 1; if (depth == 1 && f77_text_is_vecsub(i + 1)) return 1; }
        else if (lx_stmt[i] == ')') { depth = depth - 1; if (depth == 0) return 0; }
        else if (lx_stmt[i] == ',' && depth == 1 && f77_text_is_vecsub(i + 1)) return 1;
        i = i + 1;
    }
    return 0;
}
static int f77_paren_has_colon_at(int i) {
    int depth;
    if (i < 0 || i >= lx_stmt_len || lx_stmt[i] != '(') return 0;
    depth = 0;
    while (i < lx_stmt_len) {
        if (lx_stmt[i] == '\'') { i = i + 1; while (i < lx_stmt_len && lx_stmt[i] != '\'') i = i + 1; }
        else if (lx_stmt[i] == '(') {
            depth = depth + 1;
            if (depth == 1 && f77_text_is_vecsub(i + 1)) return 1;      /* a vector subscript makes a section too */
        }
        else if (lx_stmt[i] == ')') { depth = depth - 1; if (depth == 0) return 0; }
        else if (lx_stmt[i] == ':' && depth == 1) return 1;
        else if (lx_stmt[i] == ',' && depth == 1 && f77_text_is_vecsub(i + 1)) return 1;
        i = i + 1;
    }
    return 0;
}

/* Reference to CHARACTER symbol s (name already consumed): the whole
 * entity, an array element, or a substring of either.  Returns the
 * address; sets ex_ty/ex_len/ex_clen. */
/* A whole CHARACTER array is its first element's address here: what an
 * actual argument passes (f77_char_whole_ok), and nothing else -- D = C
 * assigned C(1) to D(1) and stopped (found 2026-11-08). */
static int f77_char_whole_ok;
/* The length of CHARACTER symbol s: its value, *clen the constant or -1. */
static int f77_char_lenv(int s, int *clen) {
    *clen = f77_slen[s];
    if (*clen >= 0) return f77_iconst(*clen);
    if (f77_slenv[s] >= 0) return f77_slenv[s];
    if (f77_sarg[s] && f77_decls_open && f77_inline_depth == 0) {
        /* an assumed-length dummy's LEN in a declaration, CHARACTER(LEN=
         * LEN(T)) :: C: its hidden length now, by the CHARACTER dummies
         * declared ahead of it (checked when the declarations close) */
        int i; int nh;
        nh = 0;
        for (i = 0; i < f77_ci_n && f77_ci_sym[i] != s; i++)
            if (f77_sty[f77_ci_sym[i]] == TY_CHAR) nh = nh + 1;
        if (i < f77_ci_n) {
            f77_slenv[s] = hi_emit(HI_PARAM, TY_INT, -1, -1, f77_unit_nparams + nh, NULL);
            return f77_slenv[s];
        }
    }
    f77_error("CHARACTER length is not known here");
    *clen = 1;
    return f77_iconst(1);
}
static int f77_char_ref(int s) {
    int addr;
    int lenv;
    int clen;
    if (f77_srank[s] > 0 && lx_t != T_LP && !f77_char_whole_ok)
        f77_error("a whole CHARACTER array in an expression is not supported yet");
    lenv = f77_char_lenv(s, &clen);
    if (f77_sparam[s]) addr = hi_emit(HI_SADDR, HL_ADDR_TY, -1, -1, f77_spstr[s], NULL);
    else addr = f77_sval[s];
    if (lx_t == T_LP && f77_srank[s] > 0) {
        f77_tok();
        addr = f77_subscript_addr(s);
    }
    if (lx_t == T_LP) return f77_substring(addr, lenv, clen);
    ex_ty = TY_CHAR;
    ex_hi = -1;
    ex_len = lenv;
    ex_clen = clen;
    return addr;
}

/* Call a CHARACTER-valued function: hidden result buffer and length
 * first, then the actuals, then their hidden lengths.  `rlen` is the
 * result length the caller knows. */
/* A call to a COMPLEX*16 FUNCTION: the result is four words, past the
 * two return registers, so -- as for a CHARACTER function -- the caller
 * passes a 16-byte temporary as hidden argument 0, the dummies follow, and
 * the callee writes its result there (f77_bind_unit binds the function's
 * name to that address).  fptr >= 0: a dummy procedure, called through it. */
static int f77_dcx_fcall(char *name, int fptr, int *addrs, int *lens, int nargs) {
    int out;
    int cb;
    int nc;
    int ai;
    int r;
    out = f77_dcx_temp();
    cb = h_ncarg;
    f77_carg(f77_dcx_arg(out), 0);
    nc = 1;
    for (ai = 0; ai < nargs; ai++) { f77_carg(addrs[ai], 0); nc = nc + 1; }
    for (ai = 0; ai < nargs; ai++) {
        if (lens[ai] < 0) continue;
        f77_carg(lens[ai], 0);
        nc = nc + 1;
    }
    if (fptr >= 0) r = hi_emit(HI_CALLP, TY_INT, fptr, -1, nc, NULL);
    else r = hi_emit(HI_CALL, TY_INT, -1, -1, nc, name);
    h_cbase[r] = cb; f77_dtf_after(r);
    ex_ty = TY_DCPLX; ex_hi = -1; ex_log = 0;
    return f77_dcx_mark(out);
}

/* A call to an array-valued FUNCTION (Fortran 90) of result rank `rank`:
 * the descriptor the hoist made for it (f77_afn_desc) as hidden argument
 * 0, filled in by the callee (f77_afn_copyout).  Outside the hoist -- a
 * scalar's place -- it is refused. */
static int f77_afn_call(char *name, int rank, int rty, int rlog, int rlen, int *addrs, int *lens, int nargs) {
    int cb; int nc; int ai; int r;
    ex_ty = rty; ex_hi = -1; ex_log = rlog;
    if (f77_afn_desc < 0) {
        f77_error("an array-valued FUNCTION where a scalar is wanted");
        return f77_iconst(0);
    }
    cb = h_ncarg;
    f77_carg(f77_afn_desc, 0);
    nc = 1;
    for (ai = 0; ai < nargs; ai++) { f77_carg(addrs[ai], 0); nc = nc + 1; }
    for (ai = 0; ai < nargs; ai++) {
        if (lens[ai] < 0) continue;
        f77_carg(lens[ai], 0);
        nc = nc + 1;
    }
    r = hi_emit(HI_CALL, TY_INT, -1, -1, nc, name);
    h_cbase[r] = cb; f77_dtf_after(r);
    f77_afn_desc = -1;                     /* this call's */
    f77_afn_rank = rank;
    f77_afn_len = rlen;
    ex_ty = rty; ex_hi = -1; ex_log = rlog;
    return f77_iconst(0);
}

/* A call to a FUNCTION whose result is a structure of type dt (tname
 * its name, for a refusal): its temporary as hidden argument 0, as a
 * COMPLEX*16 FUNCTION's is (f77_dcx_fcall). */
static int f77_dt_fcall(char *name, int fptr, int *addrs, int *lens, int nargs, int dt, char *tname) {
    int out; int cb; int nc; int ai; int r;
    if (dt < 0) {
        char m[F77_MAX_NAME + 60];
        sprintf(m, "no derived type %s here, the result's of %s", tname, name);
        f77_error(m);
        ex_ty = TY_INT; ex_hi = -1;
        return f77_iconst(0);
    }
    out = f77_char_temp(f77_dt_size[dt]);
    cb = h_ncarg;
    f77_carg(out, 0);
    nc = 1;
    for (ai = 0; ai < nargs; ai++) { f77_carg(addrs[ai], 0); nc = nc + 1; }
    for (ai = 0; ai < nargs; ai++) {
        if (lens[ai] < 0) continue;
        f77_carg(lens[ai], 0);
        nc = nc + 1;
    }
    if (fptr >= 0) r = hi_emit(HI_CALLP, TY_INT, fptr, -1, nc, NULL);
    else r = hi_emit(HI_CALL, TY_INT, -1, -1, nc, name);
    h_cbase[r] = cb; f77_dtf_after(r);
    ex_ty = TY_DERIVED; ex_dt = dt; ex_hi = -1; ex_log = 0;
    f77_dt_fresh = f77_dcx_mark(hi_emit(HI_ADDI, HL_ADDR_TY, out, -1, 0, NULL));
    if (f77_dt_nalloc(dt) > 0) {
        if (f77_dtf_n >= 64) { memmove(f77_dtf_v, f77_dtf_v + 1, 63 * sizeof(int)); memmove(f77_dtf_dt, f77_dtf_dt + 1, 63 * sizeof(int)); f77_dtf_n = 63; }
        f77_dtf_v[f77_dtf_n] = f77_dt_fresh; f77_dtf_dt[f77_dtf_n] = dt; f77_dtf_n = f77_dtf_n + 1;
    }
    return f77_dt_fresh;
}

static int f77_char_fcall(char *name, int rlen, int *addrs, int *lens, int nargs) {
    int tmp;
    int cb;
    int ai;
    int r;
    int nc;
    if (rlen < 0) {
        f77_error("the length of this CHARACTER function is not known at the call");
        rlen = 1;
    }
    tmp = f77_char_temp(rlen);
    cb = h_ncarg;
    f77_carg(tmp, 0);
    f77_carg(f77_iconst(rlen), 0);
    nc = 2;
    for (ai = 0; ai < nargs; ai++) {
        f77_carg(addrs[ai], 0);
        nc = nc + 1;
    }
    for (ai = 0; ai < nargs; ai++) {
        if (lens[ai] < 0) continue;
        f77_carg(lens[ai], 0);
        nc = nc + 1;
    }
    r = hi_emit(HI_CALL, TY_INT, -1, -1, nc, name);
    h_cbase[r] = cb; f77_dtf_after(r);
    ex_ty = TY_CHAR;
    ex_hi = -1;
    ex_clen = rlen;
    ex_len = f77_iconst(rlen);
    return tmp;
}

static int f77_primary1(int *intr);

/* A primary.  An intrinsic's value is its own: INT(H) of an INTEGER*2 H
 * is the node H's load gave, and it is an INTEGER, a fullword to WRITE. */
static int f77_primary(void) {
    int v; int intr;
    intr = 0;
    v = f77_primary1(&intr);
    if (intr) f77_nar_ld = -1;
    return v;
}

/* An intrinsic's optional argument about to be parsed -- the text at
 * offset `at`, or the scanner's token for at < 0: is it an OPTIONAL scalar
 * dummy of this unit, by its name alone?  Then it may be absent, and the
 * intrinsic's argument with it (12.4.1.6); the value that says whether
 * it is here, else -1.  Read where it is not, it was whatever address 0
 * holds: SCAN(S, T, BACK) with BACK absent, MAX(A1, A2, A3).
 *
 * And it is not read there at all: until f77_absent_done, the dummy's
 * address is the argument's when there is one and libf77's f77_absent
 * (zeros) when there is not, so the expression parsed in between loads
 * from something that is the program's to read.  The engines answer a
 * load from address 0 with the first instruction of crt0, which is how
 * masking the value afterwards was enough to pass; memcheck saw the load. */
static int f77_absent_sym = -1;
static int f77_absent_val;
static void f77_absent_done(void) {
    if (f77_absent_sym >= 0) f77_sval[f77_absent_sym] = f77_absent_val;
    f77_absent_sym = -1;
}
static int f77_absent_arg(int at) {
    char nm[F77_MAX_NAME];
    int k; int s; int c;
    if (at < 0) {
        if (lx_t != T_NAME) return -1;
        strcpy(nm, lex_name);
        c = lx_rp < lx_rpe ? *lx_rp : 0;
    } else {
        k = 0;
        while (at < lx_stmt_len && (lx_isalpha(lx_stmt[at]) || lx_isdigit(lx_stmt[at]) || lx_stmt[at] == '_')) {
            if (k < F77_MAX_NAME - 1) nm[k++] = lx_stmt[at];
            at = at + 1;
        }
        nm[k] = 0;
        if (k == 0) return -1;
        c = at < lx_stmt_len ? lx_stmt[at] : 0;
    }
    if (c != ',' && c != ')') return -1;
    s = f77_sym_find(nm);
    if (s < 0 || !f77_sopt[s] || !f77_sarg[s] || f77_srank[s] > 0) return -1;
    c = hi_emit(HI_SNE, TY_INT, f77_sval[s], f77_iconst(0), 0, NULL);
    f77_absent_done();
    f77_absent_sym = s;
    f77_absent_val = f77_sval[s];
    f77_sval[s] = f77_select(c, f77_sval[s], hi_emit(HI_GADDR, HL_ADDR_TY, -1, -1, 0, "f77_absent"));
    return c;
}

/* The one argument type of a specific intrinsic name, or -1 for a
 * generic name (or one this does not know). */
static int f77_specific_arg_ty(char *nm) {
    static char *ints = " IABS ISIGN IDIM FLOAT MAX0 MIN0 AMAX0 AMIN0 ";
    static char *reals = " IFIX AMOD ALOG ALOG10 AMAX1 AMIN1 MAX1 MIN1 DPROD ";
    static char *dbls = " IDINT DINT DNINT IDNINT DABS DMOD DSIGN DDIM DMAX1 DMIN1 DSQRT DEXP DLOG DLOG10 "
                        "DSIN DCOS DTAN DASIN DACOS DATAN DATAN2 DSINH DCOSH DTANH ";
    static char *cplxs = " CABS CSQRT CEXP CLOG CSIN CCOS ";
    char key[F77_MAX_NAME + 3];
    sprintf(key, " %s ", nm);
    if (strstr(ints, key)) return TY_INT;
    if (strstr(reals, key)) return TY_FLOAT;
    if (strstr(dbls, key)) return TY_DOUBLE;
    if (strstr(cplxs, key)) return TY_CPLX;
    return -1;
}

/* An intrinsic's argument just evaluated is of the kind it takes: a
 * number (not CHARACTER, not LOGICAL) for the numeric ones, COMPLEX for
 * AIMAG and CONJG, an INTEGER for the bit ones.  They compiled whatever
 * came: MIN('FOO', 'BAR') compared two addresses, ABS(.TRUE.) was 1. */
static int f77_in_arg_ok(char *nm, int in) {
    char m[F77_MAX_NAME + 60];
    int log;
    log = ex_ty == TY_INT && ex_log;
    if (ex_ty == TY_DERIVED) return 1;      /* refused where it is used */
    {
        /* a specific name takes its one type (F77 table 5): IABS(1.5)
         * was 1, DSQRT(2.0) a REAL's root */
        int want;
        want = f77_specific_arg_ty(nm);
        if (want >= 0 && (ex_ty != want || log)) {
            sprintf(m, "%s needs %s arguments", nm, want == TY_INT ? "INTEGER" : want == TY_FLOAT ? "REAL" :
                    want == TY_DOUBLE ? "DOUBLE PRECISION" : "COMPLEX");
            if (!f77_nerr) f77_error(m);
            return 0;
        }
    }
    if (in == IN_AIMAG || in == IN_CONJG) {
        if (ex_ty == TY_CPLX || ex_ty == TY_DCPLX) return 1;
        sprintf(m, "%s needs a COMPLEX argument", nm);
    } else if (in >= IN_IAND && in <= IN_IBCLR) {
        if (ex_ty == TY_INT && !log) return 1;
        sprintf(m, "%s needs INTEGER arguments", nm);
    } else if (in == IN_ABS || in == IN_MAX || in == IN_MIN || in == IN_MOD || in == IN_INT || in == IN_REAL ||
               in == IN_DBLE || in == IN_SQRT || in == IN_SIGN || in == IN_MAX1 || in == IN_MIN1 ||
               in == IN_AMAX0 || in == IN_AMIN0 || (in >= IN_SIN && in <= IN_TANH) || in == IN_AINT ||
               in == IN_ANINT || in == IN_NINT || in == IN_DIM || in == IN_DPROD || in == IN_CMPLX ||
               in == IN_DCMPLX || in == IN_CEILING || in == IN_FLOOR || in == IN_MODULO) {
        if (ex_ty != TY_CHAR && !log) return 1;
        sprintf(m, "%s needs numeric arguments, not %s", nm, log ? "LOGICAL" : "CHARACTER");
    } else return 1;
    if (!f77_nerr) f77_error(m);
    return 0;
}

static int f77_primary1(int *intr) {
    int v;
    int s;
    int save;

    ex_log = 0;
    if (lx_t == T_ICON) { f77_icon_fits(); v = f77_iconst(lex_ival); ex_ty = TY_INT; f77_tok(); return v; }
    if (lx_t == T_RCON) { v = f77_rconst(lex_dval); ex_ty = TY_FLOAT; f77_tok(); return v; }
    if (lx_t == T_DCON) {
        v = f77_dconst(lex_dval, &ex_hi); ex_ty = TY_DOUBLE; f77_tok(); return v;
    }
    if (lx_t == T_TRUE)  { v = f77_iconst(1); ex_ty = TY_INT; ex_log = 1; f77_tok(); return v; }
    if (lx_t == T_FALSE) { v = f77_iconst(0); ex_ty = TY_INT; ex_log = 1; f77_tok(); return v; }
    if (lx_t == T_SCON) {
        v = hi_emit(HI_SADDR, HL_ADDR_TY, -1, -1, lex_sidx, NULL);
        ex_ty = TY_CHAR;
        ex_hi = -1;
        ex_clen = lex_slen;
        ex_len = f77_iconst(lex_slen);
        f77_tok();
        /* 'ABCDE'(2:3): a constant's substring (F90 R609) */
        if (lx_t == T_LP && f77_paren_has_colon()) v = f77_substring(v, ex_len, ex_clen);
        return v;
    }
    if (lx_t == T_LP && lx_rp < lx_rpe && *lx_rp == '/') {
        /* (/ ... /): f77_acon_assign's, and TRANSFER's MOLD */
        f77_error("an array constructor is supported only as the right side of an array assignment");
        f77_tok();
        ex_ty = TY_INT;
        return f77_iconst(0);
    }
    if (lx_t == T_LP) {
        f77_tok();
        v = f77_expr();
        if (lx_t == T_COMMA) {
            /* (re, im): a COMPLEX constant (F77 takes constants; any
             * real expressions are accepted) */
            /* COMPLEX*16 when a part is DOUBLE PRECISION, as gfortran
             * has it; each part converted from its own type */
            int re; int im; int rty;
            int vty; int vhi; int ihi;
            vty = ex_ty; vhi = ex_hi;
            f77_tok();
            im = f77_expr();
            rty = ex_ty; ihi = ex_hi;
            if (lx_t != T_RP) f77_error("expected ) after complex constant");
            f77_tok();
            ex_log = 0;
            if (vty == TY_DOUBLE || rty == TY_DOUBLE) {
                re = f77_cvt(v, &vhi, vty, TY_DOUBLE);
                im = f77_cvt(im, &ihi, rty, TY_DOUBLE);
                ex_ty = TY_DCPLX; ex_hi = -1;
                return f77_dcx_make(re, vhi, im, ihi);
            }
            re = f77_cvt(v, &vhi, vty, TY_FLOAT);
            im = f77_cvt(im, &ihi, rty, TY_FLOAT);
            ex_ty = TY_CPLX; ex_hi = im;
            return re;
        }
        if (lx_t != T_RP) f77_error("expected )");
        f77_tok();
        return v;
    }
    if (lx_t == T_MINUS) {
        int vhi;
        f77_tok();
        /* Negation binds LOOSER than ** in F77: -X**2 is -(X**2), so
         * the operand is a power, not a primary.  For every other
         * operator the difference is invisible ((-a)*b == -(a*b)),
         * which is how binding at primary level survived until **
         * landed. */
        v = f77_power();
        save = ex_ty;
        vhi = ex_hi;
        if (save == TY_DERIVED) {
            int xo[F77_OPND_N]; int r;
            F77_OPND(xo, v);
            f77_op_try1(T_MINUS, xo, &r);
            return r;
        }
        { int xo[F77_OPND_N]; F77_OPND(xo, v); f77_opnd_check(xo, NULL, 0); }
        if (save == TY_DOUBLE) {
            ex_ty = TY_DOUBLE;
            return f77_fp64_pair1("__fp64_neg", v, vhi, &ex_hi);
        }
        if (save == TY_DCPLX) {
            int re; int reh; int im; int imh;
            re = f77_dcx_part(v, 0, &reh);
            im = f77_dcx_part(v, 1, &imh);
            re = f77_fp64_pair1("__fp64_neg", re, reh, &reh);
            im = f77_fp64_pair1("__fp64_neg", im, imh, &imh);
            ex_ty = TY_DCPLX; ex_hi = -1;
            return f77_dcx_make(re, reh, im, imh);
        }
        if (save == TY_CPLX) {
            ex_ty = TY_CPLX;
            ex_hi = hi_emit(HI_FNEG, TY_FLOAT, vhi, -1, 0, NULL);
            return hi_emit(HI_FNEG, TY_FLOAT, v, -1, 0, NULL);
        }
        if (save == TY_FLOAT) return hi_emit(HI_FNEG, TY_FLOAT, v, -1, 0, NULL);
        return hi_emit(HI_NEG, TY_INT, v, -1, 0, NULL);
    }
    if (lx_t == T_PLUS) {
        int xo[F77_OPND_N]; int r;
        f77_tok();
        v = f77_power();
        if (ex_ty != TY_DERIVED) return v;
        F77_OPND(xo, v);
        f77_op_try1(T_PLUS, xo, &r);
        return r;
    }
    if (lx_t == T_DOTOP) {
        /* a defined unary operator: it binds tightest (F90 7.1.1.1) */
        char nm[F77_MAX_NAME]; int xo[F77_OPND_N];
        strcpy(nm, lex_name);
        f77_tok();
        v = f77_primary();
        F77_OPND(xo, v);
        return f77_op_defined(nm, 1, xo, NULL);
    }
    if (lx_t == T_NAME) {
        char nm[F77_MAX_NAME];
        int u;
        int in;
        strcpy(nm, lex_name);
        if (strcmp(nm, "ASSOCIATED") == 0 && lx_rp < lx_rpe && *lx_rp == '(' && f77_sym_find(nm) < 0 && f77_find_func(nm) < 0)
            return f77_associated();
        if (lx_rp < lx_rpe && *lx_rp == '(' && f77_sym_find(nm) < 0 && f77_dt_find(nm) >= 0) {
            /* a structure constructor (Fortran 90 4.4.4) */
            int dtc;
            dtc = f77_dt_find(nm);
            f77_tok();
            return f77_dt_construct(dtc);
        }
        u = f77_find_func(nm);
        if (u < 0 && (strcmp(nm, "SELECTED_REAL_KIND") == 0 || strcmp(nm, "SELECTED_INT_KIND") == 0) &&
            lx_rp < lx_rpe && *lx_rp == '(' && f77_find_unit(nm) < 0) {
            /* a constant of its constant arguments, wherever it is */
            int ss;
            ss = f77_sym_find(nm);
            if (!(ss >= 0 && (f77_sexternal[ss] || f77_srank[ss] > 0 || f77_sarg[ss]))) {
                v = f77_cintrinsic_int();
                ex_ty = TY_INT; ex_hi = -1; ex_log = 0;
                return f77_iconst(v);
            }
        }
        /* a host's variable an internal procedure has by host association
         * -- its host FUNCTION's result among them -- is no reference to
         * a procedure of the name (it had been called, with no actuals) */
        if (u >= 0 && f77_assoc_var(nm)) u = -1;
        {
            /* an interface body of the name describes it (an external of
             * this file too): the call goes by it */
            int ib;
            ib = f77_sym_find(nm);
            if (u >= 0 && ib >= 0 && f77_sme[ib] >= 0 && f77_me_iface[f77_sme[ib]]) u = -1;
        }

        /* Inside a FUNCTION its name -- and an ENTRY's -- is the result
         * variable (F77 15.5.1; F90 12.5.2.2 without RESULT), so F(N-1)
         * there subscripts a scalar: F77 has no recursion, and F90's
         * direct recursion needs RESULT (milestone 4).  It had compiled
         * as a recursive call. */
        if (u >= 0 && f77_result_sym >= 0 && f77_inline_depth == 0 && f77_srank[f77_result_sym] == 0 &&
            lx_rp < lx_rpe && *lx_rp == '(') {
            int k;
            int is_res;
            is_res = strcmp(nm, f77_sname[f77_result_sym]) == 0;
            for (k = 0; k < f77_stfb_n; k++)
                if (f77_stfb_sym[k] == f77_result_sym && strcmp(f77_stfb_name[k], nm) == 0) is_res = 1;
            if (is_res) {
                f77_error("a FUNCTION's name is its result here: a recursive reference needs RESULT");
                ex_ty = TY_INT;
                return f77_iconst(0);
            }
        }

        /* A statement function of this unit shadows everything. */
        {
            int si;
            si = f77_stf_find(nm);
            if (si >= 0) return f77_stf_expand(si);
        }

        /* Intrinsics, unless a unit in this file defines the name --
         * a user FUNCTION shadows the intrinsic of the same name -- or
         * a dummy argument carries it (FF324(NINT, N) in the FCVS). */
        in = (u < 0) ? f77_intrinsic(nm) : IN_NONE;
        {
            int ds;
            ds = f77_sym_find(nm);
            if (ds >= 0 && (f77_sarg[ds] || f77_sexternal[ds])) in = IN_NONE;
            /* An intrinsic's name is the intrinsic only where it is
             * referenced as a function; not followed by '(' it is a
             * local variable (INTEGER LEN/30000/), and an array of that
             * name is the array.  (Found by fort370.) */
            if (in != IN_NONE && !(lx_rp < lx_rpe && *lx_rp == '(')) in = IN_NONE;
            if (in != IN_NONE && ds >= 0 && f77_srank[ds] > 0) in = IN_NONE;
        }
        if (in != IN_NONE) {
            int a; int ahi; int aty;
            int b; int bhi; int bty;
            int rty;
            int qzero_hi;
            int nm_at;
            qzero_hi = -1;
            *intr = 1;
            nm_at = (int)(lx_rts - lx_stmt);
            f77_tok();
            if (lx_t != T_LP) { f77_error("intrinsic needs arguments"); return f77_iconst(0); }
            f77_tok();
            if ((in >= IN_MAXLOC && in <= IN_MINVAL) || (in >= IN_SUM && in <= IN_DOTP)) return f77_reduce(in);
            if (in >= IN_SIZE && in <= IN_UBOUND) return f77_arr_inquiry(in);
            if (in == IN_MERGE) return f77_merge();
            if (in == IN_TRANSFER) return f77_transfer_expr(nm_at);
            if (in == IN_INQUIRY) {
                /* a constant of the argument's type: an array names its
                 * elements' type, and an expression's value is unused */
                int as;
                int t;
                int iv;
                double dv;
                if (lx_t == T_NAME && (as = f77_sym_find(lex_name)) >= 0 && f77_srank[as] > 0 &&
                    lx_rp < lx_rpe && (*lx_rp == ')' || *lx_rp == ',')) {
                    t = f77_sty[as];
                    f77_tok();
                } else {
                    f77_expr();
                    t = ex_ty;
                }
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                t = f77_inquiry(nm, t, &iv, &dv);
                ex_hi = -1; ex_log = 0;
                if (t == TY_DOUBLE) { ex_ty = TY_DOUBLE; return f77_dconst(dv, &ex_hi); }
                if (t == TY_FLOAT) { ex_ty = TY_FLOAT; return f77_rconst(dv); }
                ex_ty = TY_INT;
                return f77_iconst(t == TY_INT ? iv : 0);
            }
            if (in == IN_PRESENT) {
                /* an absent actual is passed as a null address */
                int ps;
                if (lx_t != T_NAME || (ps = f77_sym_find(lex_name)) < 0 || !f77_sopt[ps]) {
                    f77_error("PRESENT needs an OPTIONAL dummy argument");
                    return f77_iconst(0);
                }
                f77_tok();
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                ex_ty = TY_INT; ex_hi = -1; ex_log = 1;
                /* through an ADDI: an assumed-shape dummy's slot is its
                 * descriptor's address, which the guard lets only an ADDI use */
                return hi_emit(HI_SNE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, f77_sval[ps], -1, 0, NULL), f77_iconst(0), 0, NULL);
            }
            if (in == IN_ALLOCATED) {
                int as;
                if (lx_t == T_NAME && (as = f77_sym_find(lex_name)) >= 0 && f77_sty[as] == TY_DERIVED &&
                    lx_rp < lx_rpe && (*lx_rp == '%' || *lx_rp == '(')) {
                    /* an ALLOCATABLE component */
                    f77_tok();
                    if (f77_desig_follows()) {
                        if (f77_sptr[as] && f77_srank[as] == 0) as = f77_ptr_deref(as);
                        as = f77_dt_desig(as);
                    }
                    if (!f77_scalc[as]) { f77_error("ALLOCATED needs an ALLOCATABLE array"); return f77_iconst(0); }
                    if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                    ex_ty = TY_INT; ex_hi = -1; ex_log = 1;
                    return hi_emit(HI_SNE, TY_INT, hi_emit(HI_LOAD, TY_INT, f77_ptr_slot(as), -1, 0, NULL), f77_iconst(0), 0, NULL);
                }
                if (lx_t != T_NAME || (as = f77_sym_find(lex_name)) < 0 || !f77_salloc[as]) {
                    f77_error("ALLOCATED needs an ALLOCATABLE array");
                    return f77_iconst(0);
                }
                f77_tok();
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                ex_ty = TY_INT; ex_hi = -1; ex_log = 1;
                return hi_emit(HI_SNE, TY_INT, f77_desc_base(as), f77_iconst(0), 0, NULL);
            }
            {
                /* LEN is an inquiry: a whole CHARACTER array is its
                 * argument as well as an element is */
                int saved;
                if (in == IN_TRIM || in == IN_REPEAT) {
                    /* not elemental: its arguments are scalars (gfortran
                     * refuses an array; TRIM had trimmed elementwise) */
                    int at; int open;
                    open = (int)(lx_rts - lx_stmt) - 1;
                    if (f77_aex_first(open + 1, f77_match_paren(open) - 1, &at) >= 0) {
                        f77_error(in == IN_TRIM ? "TRIM's argument is a scalar" : "REPEAT's arguments are scalars");
                        return f77_iconst(0);
                    }
                }
                saved = f77_char_whole_ok;
                if (in == IN_LEN) f77_char_whole_ok = 1;
                if (lx_t == T_NAME && lx_rp < lx_rpe && *lx_rp == '=' && !(lx_rp + 1 < lx_rpe && lx_rp[1] == '=')) {
                    char m[F77_MAX_NAME + 80];
                    sprintf(m, "%s's first argument by keyword (%s=) is not supported", nm, lex_name);
                    f77_error(m);
                    return f77_iconst(0);
                }
                a = f77_expr(); aty = ex_ty; ahi = ex_hi;
                f77_char_whole_ok = saved;
                if (!f77_in_arg_ok(nm, in)) return f77_iconst(0);
            }

            if (in == IN_ADJUSTL || in == IN_ADJUSTR || in == IN_REPEAT || in == IN_SCAN || in == IN_VERIFY) {
                /* Fortran 90's CHARACTER intrinsics, in libf77: a result
                 * in its scratch ring (as // of an assumed length's) */
                int alen; int aclen; int args[6]; int r;
                alen = ex_len; aclen = ex_clen;
                if (aty != TY_CHAR) { f77_error("this intrinsic needs a CHARACTER argument"); return f77_iconst(0); }
                if (in == IN_ADJUSTL || in == IN_ADJUSTR) {
                    if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                    args[0] = a; args[1] = alen; args[2] = f77_iconst(in == IN_ADJUSTR);
                    r = f77_call_i("f77_adjust", 3, args);
                    ex_ty = TY_CHAR; ex_hi = -1; ex_log = 0; ex_len = alen; ex_clen = aclen;
                    return r;
                }
                if (lx_t != T_COMMA) { f77_error("this intrinsic needs two arguments"); return f77_iconst(0); }
                f77_tok();
                f77_kw_skip(in == IN_REPEAT ? "NCOPIES" : "SET");
                b = f77_expr(); bty = ex_ty;
                if (in == IN_REPEAT) {
                    int c;
                    if (bty != TY_INT || ex_log) { f77_error("REPEAT's NCOPIES is an INTEGER"); return f77_iconst(0); }
                    if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                    if (f77_hconst(b, &c) && c < 0) { f77_error("REPEAT's NCOPIES is less than 0"); return f77_iconst(0); }
                    args[0] = a; args[1] = alen; args[2] = b;
                    r = f77_call_i("f77_repeat", 3, args);
                    ex_ty = TY_CHAR; ex_hi = -1; ex_log = 0;
                    ex_len = hi_emit(HI_MUL, TY_INT, alen, b, 0, NULL);
                    ex_clen = aclen >= 0 && f77_hconst(b, &c) ? aclen * c : -1;
                    if (ex_clen >= 0) ex_len = f77_iconst(ex_clen);
                    return r;
                }
                if (bty != TY_CHAR) { f77_error("this intrinsic needs CHARACTER arguments"); return f77_iconst(0); }
                args[0] = a; args[1] = alen; args[2] = b; args[3] = ex_len; args[4] = f77_iconst(0);
                args[5] = f77_iconst(in == IN_VERIFY);
                if (lx_t == T_COMMA) {
                    f77_tok();
                    int here;
                    f77_kw_skip("BACK");
                    here = f77_absent_arg(-1);
                    args[4] = f77_expr();
                    f77_absent_done();
                    if (ex_ty != TY_INT || !ex_log) { f77_error("BACK is LOGICAL"); return f77_iconst(0); }
                    args[4] = hi_emit(HI_SNE, TY_INT, args[4], f77_iconst(0), 0, NULL);
                    if (here >= 0) args[4] = hi_emit(HI_AND, TY_INT, args[4], here, 0, NULL);
                }
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                ex_ty = TY_INT; ex_hi = -1; ex_log = 0;
                return f77_call_i("f77_scanset", 6, args);
            }

            if (in >= IN_IAND && in <= IN_IBCLR) {
                int v[3];
                int n;
                int want;
                v[0] = a;
                n = 1;
                if (aty != TY_INT) f77_error("this intrinsic needs INTEGER arguments");
                while (lx_t == T_COMMA && n < 3) {
                    f77_tok();
                    v[n] = f77_expr();
                    if (!f77_in_arg_ok(nm, in)) return f77_iconst(0);
                    n = n + 1;
                }
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                want = in == IN_NOT ? 1 : (in == IN_ISHFTC || in == IN_IBITS) ? 3 : 2;
                if (n != want) { f77_error("wrong number of arguments to a bit intrinsic"); return f77_iconst(0); }
                ex_ty = TY_INT; ex_hi = -1; ex_log = 0;
                return f77_bits(in, v);
            }

            if (in == IN_CMPLX) {
                /* CMPLX(X [, Y] [, KIND]) (Fortran 90): of kind 8 it is
                 * DCMPLX */
                int im; int imhi; int imty; int k; int has_y; int kn;
                int a0; int a0hi; int here;
                im = -1; imhi = -1; imty = -1; k = 4; has_y = 0; kn = 0; here = -1;
                if (lx_t == T_COMMA) {
                    f77_tok();
                    if (lx_t == T_NAME && strcmp(lex_name, "KIND") == 0 && lx_rp < lx_rpe && *lx_rp == '=') kn = 1;
                    else {
                        here = f77_absent_arg(-1);
                        im = f77_expr(); imhi = ex_hi; imty = ex_ty;
                        f77_absent_done();
                        if (!f77_in_arg_ok(nm, in)) return f77_iconst(0);
                        has_y = 1;
                        if (lx_t == T_COMMA) { f77_tok(); kn = 1; }
                    }
                }
                if (kn) {
                    if (lx_t == T_NAME && strcmp(lex_name, "KIND") == 0 && lx_rp < lx_rpe && *lx_rp == '=') { f77_tok(); f77_tok(); }
                    if (!f77_const_int(&k) || f77_kind_ty(TY_CPLX, k) < 0) { f77_error("this kind is not supported"); return f77_iconst(0); }
                }
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                if (has_y && (aty == TY_CPLX || aty == TY_DCPLX || imty == TY_CPLX || imty == TY_DCPLX)) { f77_error("CMPLX(x, y) needs x and y not COMPLEX"); return f77_iconst(0); }
                if (has_y && (aty == TY_CHAR || imty == TY_CHAR)) { f77_error("CMPLX needs numeric arguments"); return f77_iconst(0); }
                ex_log = 0;
                if (k == 8) {
                    ex_ty = TY_DCPLX;
                    if (has_y) {
                        a = f77_cvt(a, &ahi, aty, TY_DOUBLE);
                        im = f77_cvt(im, &imhi, imty, TY_DOUBLE);
                        if (here >= 0) { im = f77_select(here, im, f77_iconst(0)); imhi = f77_select(here, imhi, f77_iconst(0)); }
                        ex_hi = -1;
                        return f77_dcx_make(a, ahi, im, imhi);
                    }
                    a = f77_cvt(a, &ahi, aty, TY_DCPLX);
                    ex_hi = -1;
                    return a;
                }
                a0 = a; a0hi = ahi;
                a = f77_cvt(a, &ahi, aty, TY_FLOAT);
                if (has_y) {
                    im = f77_cvt(im, &imhi, imty, TY_FLOAT);
                    if (here >= 0) im = f77_select(here, im, f77_rconst(0.0));     /* Y absent: 0 */
                }
                else if (aty == TY_CPLX) im = ahi;
                else if (aty == TY_DCPLX) {         /* CMPLX of a COMPLEX*16: each part narrowed */
                    im = f77_cvt(a0, &a0hi, TY_DCPLX, TY_CPLX);
                    im = a0hi;
                } else im = f77_rconst(0.0);
                ex_ty = TY_CPLX; ex_hi = im;
                return a;
            }
            if (in == IN_DCMPLX ||
                (aty == TY_DCPLX && (in == IN_AIMAG || in == IN_CONJG || in == IN_REAL || in == IN_DBLE))) {
                /* COMPLEX*16: DCMPLX(x [,y]); and of a COMPLEX*16, as
                 * gfortran has them, REAL, DBLE and DREAL the real part
                 * and AIMAG and DIMAG the imaginary, each DOUBLE
                 * PRECISION, CONJG and DCONJG a COMPLEX*16 */
                int re;
                int rehi;
                int im;
                int imhi;
                if (in == IN_DCMPLX) {
                    if (lx_t == T_COMMA) {
                        rehi = ahi;
                        re = f77_cvt(a, &rehi, aty, TY_DOUBLE);
                        f77_tok();
                        im = f77_expr();
                        imhi = ex_hi;
                        if (ex_ty == TY_CPLX || ex_ty == TY_DCPLX) f77_error("DCMPLX(x, y) needs x and y not COMPLEX");
                        im = f77_cvt(im, &imhi, ex_ty, TY_DOUBLE);
                        if (aty == TY_CPLX || aty == TY_DCPLX) f77_error("DCMPLX(x, y) needs x and y not COMPLEX");
                        if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                        ex_ty = TY_DCPLX; ex_hi = -1; ex_log = 0;
                        return f77_dcx_make(re, rehi, im, imhi);
                    }
                    if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                    a = f77_cvt(a, &ahi, aty, TY_DCPLX);
                    ex_ty = TY_DCPLX; ex_hi = -1; ex_log = 0;
                    return a;
                }
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                ex_log = 0;
                if (in == IN_REAL || in == IN_DBLE || in == IN_AIMAG) {
                    re = f77_dcx_part(a, in == IN_AIMAG ? 1 : 0, &rehi);
                    ex_ty = TY_DOUBLE; ex_hi = rehi;
                    return re;
                }
                /* CONJG: the imaginary part's sign bit flipped */
                re = f77_dcx_part(a, 0, &rehi);
                im = f77_dcx_part(a, 1, &imhi);
                imhi = hi_emit(HI_XOR, TY_INT, imhi, f77_iconst((int)0x80000000u), 0, NULL);
                ex_ty = TY_DCPLX; ex_hi = -1;
                return f77_dcx_make(re, rehi, im, imhi);
            }
            if (in == IN_AIMAG || in == IN_CONJG) {
                if (aty != TY_CPLX) { a = f77_cvt(a, &ahi, aty, TY_CPLX); }
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                if (in == IN_AIMAG) { ex_ty = TY_FLOAT; ex_hi = -1; return ahi; }
                ex_ty = TY_CPLX;
                ex_hi = hi_emit(HI_FNEG, TY_FLOAT, ahi, -1, 0, NULL);
                return a;
            }
            if (aty == TY_DCPLX && (in == IN_SQRT || in == IN_EXP || in == IN_LOG ||
                                    in == IN_SIN || in == IN_COS)) {
                /* the COMPLEX*16 transcendentals: in the runtime, into a
                 * fresh temporary */
                int args[2];
                int out;
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                out = f77_dcx_temp();
                args[0] = f77_dcx_arg(out); args[1] = f77_dcx_arg(a);
                f77_call_i(in == IN_SQRT ? "f77_zsqrt" : in == IN_EXP ? "f77_zexp" :
                           in == IN_LOG ? "f77_zlog" : in == IN_SIN ? "f77_zsin" : "f77_zcos", 2, args);
                ex_ty = TY_DCPLX; ex_hi = -1; ex_log = 0;
                return f77_dcx_mark(out);
            }
            if (aty != TY_DCPLX &&
                (strcmp(nm, "CDSQRT") == 0 || strcmp(nm, "ZSQRT") == 0 || strcmp(nm, "CDEXP") == 0 ||
                 strcmp(nm, "ZEXP") == 0 || strcmp(nm, "CDLOG") == 0 || strcmp(nm, "ZLOG") == 0 ||
                 strcmp(nm, "CDSIN") == 0 || strcmp(nm, "ZSIN") == 0 || strcmp(nm, "CDCOS") == 0 ||
                 strcmp(nm, "ZCOS") == 0 || strcmp(nm, "CDABS") == 0 || strcmp(nm, "ZABS") == 0)) {
                f77_error("this intrinsic needs a COMPLEX*16 argument");
                return f77_iconst(0);
            }
            if (aty == TY_DCPLX && in == IN_ABS) {
                /* |z| of a COMPLEX*16: hypot in the runtime, a double back */
                int args[1];
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                args[0] = f77_dcx_arg(a);
                a = f77_call_i("f77_zabs", 1, args);
                ex_hi = hi_emit(HI_CALLHI, TY_INT, a, -1, 0, NULL);
                ex_ty = TY_DOUBLE; ex_log = 0;
                return a;
            }
            if (aty == TY_CPLX && (in == IN_ABS || in == IN_SQRT || in == IN_EXP ||
                                   in == IN_LOG || in == IN_SIN || in == IN_COS)) {
                /* CABS and the complex transcendentals: in the runtime */
                int args[4];
                int out;
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                if (in == IN_ABS) {
                    args[0] = a; args[1] = ahi;
                    a = f77_call_i("f77_cabs", 2, args);
                    h_ty[a] = TY_FLOAT;
                    ex_ty = TY_FLOAT; ex_hi = -1;
                    return a;
                }
                out = f77_char_temp(8);
                args[0] = out; args[1] = a; args[2] = ahi;
                f77_call_i(in == IN_SQRT ? "f77_csqrt" : in == IN_EXP ? "f77_cexp" :
                           in == IN_LOG ? "f77_clog" : in == IN_SIN ? "f77_csin" : "f77_ccos",
                           3, args);
                return f77_load_at(out, TY_CPLX);
            }
            if (aty != TY_CPLX &&
                (strcmp(nm, "CSQRT") == 0 || strcmp(nm, "CEXP") == 0 || strcmp(nm, "CLOG") == 0 ||
                 strcmp(nm, "CSIN") == 0 || strcmp(nm, "CCOS") == 0 || strcmp(nm, "CABS") == 0)) {
                f77_error("this intrinsic needs a COMPLEX argument");
                return f77_iconst(0);
            }

            if (in == IN_TRIM || in == IN_LEN_TRIM) {
                /* the string less its trailing blanks: its own storage,
                 * a shorter length -- a substring (1:LEN_TRIM) */
                int args[2];
                int l;
                if (aty != TY_CHAR) { f77_error("this intrinsic needs a CHARACTER argument"); return f77_iconst(0); }
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                args[0] = a; args[1] = ex_len;
                l = f77_call_i("f77_len_trim", 2, args);
                ex_hi = -1;
                if (in == IN_LEN_TRIM) { ex_ty = TY_INT; return l; }
                ex_ty = TY_CHAR; ex_clen = -1; ex_len = l;
                return a;
            }
            if (in >= IN_LEN && in <= IN_LLT) {
                int alen;
                int args[4];
                alen = ex_len;
                if (in == IN_CHAR) {
                    int tmp;
                    a = f77_cvt(a, &ahi, aty, TY_INT);
                    if (lx_t == T_COMMA && strcmp(nm, "CHAR") == 0) {
                        /* CHAR(I, KIND) (Fortran 90): one kind of CHARACTER here */
                        int k;
                        f77_tok();
                        if (lx_t == T_NAME && strcmp(lex_name, "KIND") == 0 && lx_rp < lx_rpe && *lx_rp == '=') { f77_tok(); f77_tok(); }
                        if (!f77_const_int(&k) || k != 1) { f77_error("CHAR's KIND is 1 here"); return f77_iconst(0); }
                    }
                    if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                    tmp = f77_char_temp(1);
                    hi_emit(HI_STORE, TY_CHAR, tmp, a, 0, NULL);
                    ex_ty = TY_CHAR; ex_hi = -1; ex_clen = 1; ex_len = f77_iconst(1);
                    return tmp;
                }
                if (aty != TY_CHAR) { f77_error("this intrinsic needs a CHARACTER argument"); return f77_iconst(0); }
                if (in == IN_LEN) {
                    if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                    ex_ty = TY_INT; ex_hi = -1;
                    return alen;
                }
                if (in == IN_ICHAR) {
                    if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                    ex_ty = TY_INT; ex_hi = -1;
                    return hi_emit(HI_LOAD, TY_CHAR | TY_UNSIGNED, a, -1, 0, NULL);
                }
                /* INDEX and the lexical comparisons: two CHARACTER args */
                if (lx_t != T_COMMA) { f77_error("this intrinsic needs two arguments"); return f77_iconst(0); }
                f77_tok();
                if (in == IN_INDEX) f77_kw_skip("SUBSTRING");
                b = f77_expr(); bty = ex_ty;
                if (bty != TY_CHAR) { f77_error("this intrinsic needs CHARACTER arguments"); return f77_iconst(0); }
                args[0] = a; args[1] = alen; args[2] = b; args[3] = ex_len;
                if (in == IN_INDEX && lx_t == T_COMMA) {
                    /* Fortran 90's BACK: the last occurrence */
                    int bk; int c;
                    f77_tok();
                    int here;
                    f77_kw_skip("BACK");
                    here = f77_absent_arg(-1);
                    bk = f77_expr();
                    f77_absent_done();
                    if (ex_ty != TY_INT || !ex_log) { f77_error("BACK is LOGICAL"); return f77_iconst(0); }
                    if (here >= 0) bk = hi_emit(HI_AND, TY_INT, hi_emit(HI_SNE, TY_INT, bk, f77_iconst(0), 0, NULL), here, 0, NULL);
                    if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                    ex_ty = TY_INT; ex_hi = -1; ex_log = 0;
                    if (f77_hconst(bk, &c)) return f77_call_i(c ? "f77_index_back" : "f77_index", 4, args);
                    {
                        int f; int l;
                        f = f77_call_i("f77_index", 4, args);
                        l = f77_call_i("f77_index_back", 4, args);
                        return f77_select(hi_emit(HI_SNE, TY_INT, bk, f77_iconst(0), 0, NULL), l, f);
                    }
                }
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                ex_ty = TY_INT; ex_hi = -1;
                if (in == IN_INDEX) return f77_call_i("f77_index", 4, args);
                a = f77_call_i("f77_strcmp", 4, args);
                ex_log = 1;
                if (in == IN_LGE) return hi_emit(HI_SGE, TY_INT, a, f77_iconst(0), 0, NULL);
                if (in == IN_LGT) return hi_emit(HI_SGT, TY_INT, a, f77_iconst(0), 0, NULL);
                if (in == IN_LLE) return hi_emit(HI_SLE, TY_INT, a, f77_iconst(0), 0, NULL);
                return hi_emit(HI_SLT, TY_INT, a, f77_iconst(0), 0, NULL);
            }

            if (in == IN_ABS) {
                a = f77_abs(a, aty, &ahi);
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                ex_ty = aty; ex_hi = ahi;
                return a;
            }
            if (in == IN_CEILING || in == IN_FLOOR) {
                /* the INTEGER next above (below) x: truncate, and step
                 * by one when the truncation went the other way */
                int t; int b; int bhi2; int c;
                if (!f77_int_kind_arg()) return f77_iconst(0);
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                if (aty != TY_FLOAT && aty != TY_DOUBLE) { f77_error("CEILING and FLOOR need a REAL or DOUBLE PRECISION argument"); return f77_iconst(0); }
                bhi2 = ahi;
                t = f77_cvt(a, &bhi2, aty, TY_INT);
                bhi2 = -1;
                b = f77_cvt(t, &bhi2, TY_INT, aty);
                if (aty == TY_DOUBLE) {
                    c = in == IN_CEILING ? f77_fp64_call2("__fp64_lt", b, bhi2, a, ahi, NULL)
                                         : f77_fp64_call2("__fp64_lt", a, ahi, b, bhi2, NULL);
                } else {
                    c = in == IN_CEILING ? hi_emit(HI_FLT, TY_INT, b, a, 0, NULL)
                                         : hi_emit(HI_FLT, TY_INT, a, b, 0, NULL);
                }
                ex_ty = TY_INT; ex_hi = -1; ex_log = 0;
                return hi_emit(in == IN_CEILING ? HI_ADD : HI_SUB, TY_INT, t, c, 0, NULL);
            }
            if (in == IN_EXPONENT) {
                /* frexp's exponent, in the runtime; 0 for 0 */
                int cb; int r;
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                if (aty != TY_FLOAT && aty != TY_DOUBLE) { f77_error("EXPONENT needs a REAL or DOUBLE PRECISION argument"); return f77_iconst(0); }
                a = f77_cvt(a, &ahi, aty, TY_DOUBLE);
                cb = h_ncarg;
                f77_carg(a, 1);
                f77_carg(ahi, 2);
                r = hi_emit(HI_CALL, TY_INT, -1, -1, 2, "f77_exponent");
                h_cbase[r] = cb; f77_dtf_after(r);
                ex_ty = TY_INT; ex_hi = -1; ex_log = 0;
                return r;
            }
            if (in == IN_LOGICAL) {
                /* LOGICAL(L [, KIND]): one kind of LOGICAL here */
                if (!ex_log) { f77_error("LOGICAL needs a LOGICAL argument"); return f77_iconst(0); }
                if (lx_t == T_COMMA) {
                    int k;
                    f77_tok();
                    if (lx_t == T_NAME && strcmp(lex_name, "KIND") == 0 && lx_rp < lx_rpe && *lx_rp == '=') { f77_tok(); f77_tok(); }
                    if (!f77_const_int(&k) || k != 4) { f77_error("LOGICAL's KIND is 4 here"); return f77_iconst(0); }
                }
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                ex_ty = TY_INT; ex_hi = -1; ex_log = 1;
                return a;
            }
            if (in == IN_MODULO || in == IN_FRACTION || in == IN_SETEXP || in == IN_SCALE || in == IN_NEAREST ||
                in == IN_SPACING || in == IN_RRSPACING) {
                /* the numeric model's (13.13): in the runtime, in double,
                 * a REAL's answer a float's (the last argument says) */
                static char *fn[] = { "f77_modulo_d", "f77_fraction", "f77_set_exponent", "f77_scale", "f77_nearest",
                                      "f77_spacing", "f77_rrspacing" };
                int which; int isd; int r; int rhi;
                which = in == IN_MODULO ? 0 : in == IN_FRACTION ? 1 : in == IN_SETEXP ? 2 : in == IN_SCALE ? 3 :
                        in == IN_NEAREST ? 4 : in == IN_SPACING ? 5 : 6;
                b = -1; bhi = -1; bty = -1;
                if (which == 0 || which == 2 || which == 3 || which == 4) {
                    if (lx_t != T_COMMA) { f77_error("this intrinsic needs two arguments"); return f77_iconst(0); }
                    f77_tok();
                    b = f77_expr(); bty = ex_ty; bhi = ex_hi;
                if (!f77_in_arg_ok(nm, in)) return f77_iconst(0);
                }
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                if (which == 0 && aty == TY_INT && bty == TY_INT) {
                    int args[2];
                    args[0] = a; args[1] = b;
                    r = f77_call_i("f77_modulo_i", 2, args);
                    ex_ty = TY_INT; ex_hi = -1; ex_log = 0;
                    return r;
                }
                if (which == 0) {
                    if ((aty != TY_FLOAT && aty != TY_DOUBLE) || aty != bty) { f77_error("MODULO's arguments are both INTEGER or both REAL of one kind"); return f77_iconst(0); }
                } else if (aty != TY_FLOAT && aty != TY_DOUBLE) { f77_error("this intrinsic needs a REAL or DOUBLE PRECISION argument"); return f77_iconst(0); }
                if ((which == 2 || which == 3) && bty != TY_INT) { f77_error("SET_EXPONENT and SCALE take an INTEGER second argument"); return f77_iconst(0); }
                if (which == 4 && bty != TY_FLOAT && bty != TY_DOUBLE) { f77_error("NEAREST's S is REAL"); return f77_iconst(0); }
                isd = aty == TY_DOUBLE;
                a = f77_cvt(a, &ahi, aty, TY_DOUBLE);
                if (which == 0 || which == 4) {
                    b = f77_cvt(b, &bhi, bty, TY_DOUBLE);
                    r = f77_rt_d(fn[which], a, ahi, b, bhi, 1, f77_iconst(isd), -1, &rhi);
                } else if (which == 2) r = f77_rt_d(fn[which], a, ahi, -1, -1, 1, b, -1, &rhi);
                else if (which == 3) r = f77_rt_d(fn[which], a, ahi, -1, -1, 2, b, f77_iconst(isd), &rhi);
                else if (which == 1) r = f77_rt_d(fn[which], a, ahi, -1, -1, 0, -1, -1, &rhi);
                else r = f77_rt_d(fn[which], a, ahi, -1, -1, 1, f77_iconst(isd), -1, &rhi);
                r = f77_cvt(r, &rhi, TY_DOUBLE, aty);
                ex_ty = aty; ex_hi = aty == TY_DOUBLE ? rhi : -1; ex_log = 0;
                return r;
            }
            if (in == IN_INT || in == IN_REAL || in == IN_DBLE) {
                rty = (in == IN_INT) ? TY_INT : (in == IN_REAL ? TY_FLOAT : TY_DOUBLE);
                if (lx_t == T_COMMA && in != IN_DBLE) {
                    /* REAL(X, KIND), INT(X, KIND) (Fortran 90) */
                    f77_tok();
                    if (lx_t == T_NAME && strcmp(lex_name, "KIND") == 0 && lx_rp < lx_rpe && *lx_rp == '=') { f77_tok(); f77_tok(); }
                    {
                        int k;
                        rty = f77_const_int(&k) ? f77_kind_ty(rty, k) : -1;
                    }
                    if (rty < 0) { f77_error("this kind is not supported"); return f77_iconst(0); }
                }
                a = f77_cvt(a, &ahi, aty, rty);
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                ex_ty = rty; ex_hi = ahi;
                if (rty == TY_FLOAT) ex_hi = -1;
                return a;
            }
            if (in == IN_SQRT) {
                /* SLOW-32 has FSQRT, but the HI_FSQRT path is only wired
                 * for single-value doubles; the pair form goes through
                 * libm, which the DBT intercepts to a native call. */
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                if (aty == TY_DOUBLE) {
                    /* Inlined by the backend to a single FSQRT.D; the
                     * symbol never reaches the linker. */
                    ex_ty = TY_DOUBLE;
                    return f77_fp64_pair1("__fp64_sqrt", a, ahi, &ex_hi);
                }
                {
                    a = f77_cvt(a, &ahi, aty, TY_FLOAT);
                    ex_ty = TY_FLOAT;
                    return f77_fp64_call1("__fp32_sqrt", a, NULL);
                }
            }

            if (in == IN_AINT || in == IN_ANINT || in == IN_NINT) {
                /* trunc / round by the libm names the DBT intercepts
                 * (math_soft.c has them for the interpreters).  The
                 * D-specific names force the double path; NINT is
                 * ANINT followed by the integer conversion. */
                int dbl;
                int rk;
                char *fn;
                rk = -1;
                if (in == IN_NINT && strcmp(nm, "NINT") == 0 && !f77_int_kind_arg()) return f77_iconst(0);
                if (lx_t == T_COMMA && (strcmp(nm, "AINT") == 0 || strcmp(nm, "ANINT") == 0)) {
                    /* AINT(A, KIND), ANINT(A, KIND) (Fortran 90) */
                    int k;
                    f77_tok();
                    if (lx_t == T_NAME && strcmp(lex_name, "KIND") == 0 && lx_rp < lx_rpe && *lx_rp == '=') { f77_tok(); f77_tok(); }
                    rk = f77_const_int(&k) ? f77_kind_ty(TY_FLOAT, k) : -1;
                    if (rk < 0) { f77_error("this kind is not supported"); return f77_iconst(0); }
                }
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                dbl = (aty == TY_DOUBLE) || (in != IN_NINT && nm[0] == 'D') ||
                      strcmp(nm, "IDNINT") == 0;
                if (dbl) {
                    a = f77_cvt(a, &ahi, aty, TY_DOUBLE);
                    fn = (in == IN_AINT) ? "trunc" : "round";
                    a = f77_libm_d1(fn, a, ahi, &ahi);
                    aty = TY_DOUBLE;
                } else {
                    a = f77_cvt(a, &ahi, aty, TY_FLOAT);
                    fn = (in == IN_AINT) ? "truncf" : "roundf";
                    a = f77_libm_f1(fn, a);
                    aty = TY_FLOAT;
                }
                if (in == IN_NINT) {
                    a = f77_cvt(a, &ahi, aty, TY_INT);
                    aty = TY_INT;
                }
                if (rk >= 0 && rk != aty) {
                    a = f77_cvt(a, &ahi, aty, rk);
                    aty = rk;
                }
                ex_ty = aty; ex_hi = aty == TY_DOUBLE ? ahi : -1;
                return a;
            }

            if (in >= IN_SIN && in <= IN_TANH) {
                /* A D-prefixed specific name (DSIN, DATAN2, ...) forces
                 * the double path even for a non-double argument; the
                 * generic names dispatch on the argument's type. */
                int dbl;
                dbl = (aty == TY_DOUBLE) || (nm[0] == 'D');
                if (in == IN_ATAN2) {
                    if (lx_t != T_COMMA) {
                        f77_error("ATAN2 needs two arguments");
                        return f77_iconst(0);
                    }
                    f77_tok();
                    b = f77_expr(); bty = ex_ty; bhi = ex_hi;
                if (!f77_in_arg_ok(nm, in)) return f77_iconst(0);
                    if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                    if (dbl || bty == TY_DOUBLE) {
                        a = f77_cvt(a, &ahi, aty, TY_DOUBLE);
                        b = f77_cvt(b, &bhi, bty, TY_DOUBLE);
                        ex_ty = TY_DOUBLE;
                        return f77_libm_d2("atan2", a, ahi, b, bhi, &ex_hi);
                    }
                    a = f77_cvt(a, &ahi, aty, TY_FLOAT);
                    b = f77_cvt(b, &bhi, bty, TY_FLOAT);
                    ex_ty = TY_FLOAT;
                    return f77_libm_f2("atan2f", a, b);
                }
                if (lx_t == T_RP) f77_tok(); else f77_error("expected )");
                if (dbl) {
                    a = f77_cvt(a, &ahi, aty, TY_DOUBLE);
                    ex_ty = TY_DOUBLE;
                    return f77_libm_d1(f77_tr_name(in, 1), a, ahi, &ex_hi);
                }
                a = f77_cvt(a, &ahi, aty, TY_FLOAT);
                ex_ty = TY_FLOAT;
                return f77_libm_f1(f77_tr_name(in, 0), a);
            }

            /* Binary and n-ary forms: MAX/MIN fold pairwise. */
            for (;;) {
                int here;
                if (lx_t != T_COMMA) break;
                f77_tok();
                here = f77_absent_arg(-1);
                b = f77_expr(); bty = ex_ty; bhi = ex_hi;
                f77_absent_done();
                if (!f77_in_arg_ok(nm, in)) return f77_iconst(0);
                rty = f77_balance(&a, &ahi, aty, &b, &bhi, bty);
                if (in == IN_MAX || in == IN_MAX1 || in == IN_AMAX0 ||
                    in == IN_MIN || in == IN_MIN1 || in == IN_AMIN0) {
                    if (here >= 0) {
                        /* an argument that is absent takes no part: it is
                         * the one beside it */
                        b = f77_select(here, b, a);
                        if (rty == TY_DOUBLE) bhi = f77_select(here, bhi, ahi);
                    }
                    a = f77_minmax(in == IN_MAX || in == IN_MAX1 || in == IN_AMAX0,
                                   a, ahi, b, bhi, rty, &ahi);
                } else if (in == IN_MOD) {
                    if (rty == TY_INT) {
                        a = hi_emit(HI_REM, TY_INT, a, b, 0, NULL);
                    } else {
                        /* fmod: exact, A's sign (a zero's too), and any
                         * quotient -- A - INT(A/P)*P, as this was, lost
                         * -0.0 and went through an INTEGER that MOD(1E20,
                         * 3.0)'s quotient does not fit */
                        if (rty == TY_DOUBLE) a = f77_libm_d2("fmod", a, ahi, b, bhi, &ahi);
                        else a = f77_libm_f2("fmodf", a, b);
                    }
                } else if (in == IN_DIM) {
                    /* max(a - b, 0) in the operands' type */
                    int zero;
                    int zhi;
                    zhi = -1;
                    if (rty == TY_DOUBLE) {
                        a = f77_fp64_call2("__fp64_sub", a, ahi, b, bhi, &ahi);
                        zero = f77_dconst(0.0, &zhi);
                    } else if (rty == TY_FLOAT) {
                        a = hi_emit(HI_FSUB, TY_FLOAT, a, b, 0, NULL);
                        zero = f77_rconst(0.0);
                    } else {
                        a = hi_emit(HI_SUB, TY_INT, a, b, 0, NULL);
                        zero = f77_iconst(0);
                    }
                    a = f77_minmax(1, a, ahi, zero, zhi, rty, &ahi);
                } else if (in == IN_DPROD) {
                    a = f77_cvt(a, &ahi, rty, TY_DOUBLE);
                    b = f77_cvt(b, &bhi, rty, TY_DOUBLE);
                    a = f77_fp64_call2("__fp64_mul", a, ahi, b, bhi, &ahi);
                    rty = TY_DOUBLE;
                } else if (in == IN_SIGN) {
                    /* |a| with the sign of b -- its sign bit, so a negative
                     * zero's too (Fortran 95, 13.14.98: a processor that
                     * tells the zeros apart, and IEEE's does) */
                    int neg;
                    a = f77_abs(a, rty, &ahi);
                    if (rty == TY_DOUBLE) {
                        neg = hi_emit(HI_AND, TY_INT, bhi, f77_iconst(0x80000000), 0, NULL);
                        ahi = hi_emit(HI_OR, TY_INT, ahi, neg, 0, NULL);
                    } else if (rty == TY_FLOAT) {
                        neg = hi_emit(HI_AND, TY_INT, b, f77_iconst(0x80000000), 0, NULL);
                        a = hi_emit(HI_OR, TY_INT, a, neg, 0, NULL);
                    } else {
                        neg = hi_emit(HI_SLT, TY_INT, b, f77_iconst(0), 0, NULL);
                        a = f77_select(neg, hi_emit(HI_NEG, TY_INT, a, -1, 0, NULL), a);
                    }
                }
                aty = rty;
            }
            if (lx_t == T_RP) f77_tok(); else f77_error("expected ) after intrinsic");
            if (in == IN_MAX1 || in == IN_MIN1) {
                a = f77_cvt(a, &ahi, aty, TY_INT);
                aty = TY_INT;
            } else if (in == IN_AMAX0 || in == IN_AMIN0) {
                a = f77_cvt(a, &ahi, aty, TY_FLOAT);
                aty = TY_FLOAT;
            }
            ex_ty = aty; ex_hi = ahi;
            return a;
        }

        if (u >= 0 && u == f77_cur_unit && f77_uresult[u][0] && f77_inline_depth == 0 && !f77_urecur[u]) {
            char m[F77_MAX_NAME + 60];
            sprintf(m, "%s is not RECURSIVE: it cannot reference itself", nm);
            f77_error(m);
        }
        if (u >= 0 && (u != f77_cur_unit || f77_uresult[u][0])) {
            /* FUNCTION reference: by-reference actuals, result in the
             * usual return register (plus its hi word for a double).
             * Its own, inside a FUNCTION with RESULT, is a recursive
             * call (Fortran 90). */
            int cb;
            int nargs;
            int nc;
            int r;
            int rty;
            int addrs[F77_MAX_ACTUALS];
            int lens[F77_MAX_ACTUALS];
            int aas[F77_MAX_ACTUALS];
            int tys[F77_MAX_ACTUALS];
            char kws[F77_MAX_ACTUALS][F77_MAX_NAME];
            int pss[F77_MAX_ACTUALS];
            int aamk;
            int ai;
            int mk;
            int el;
            mk = f77_tfree_mark();
            aamk = f77_naa;
            f77_tok();
            el = f77_elem_ref(nm, 0);
            if (!el) f77_hoist_actuals();
            nargs = 0;
            if (lx_t == T_LP) {
                f77_tok();
                if (lx_t != T_RP) {
                    for (;;) {
                        /* Evaluate every actual BEFORE reserving any
                         * h_carg slots: an actual may itself contain a
                         * call, which would otherwise interleave its
                         * arguments with ours. */
                        if (nargs < F77_MAX_ACTUALS) {
                            f77_kw_take(kws[nargs]);
                            addrs[nargs] = f77_actual(el); lens[nargs] = f77_act_len; aas[nargs] = f77_act_aa; pss[nargs] = f77_act_pslot; tys[nargs] = f77_act_ty;
                        }
                        else f77_actual(el);
                        nargs = nargs + 1;
                        if (lx_t != T_COMMA) break;
                        f77_tok();
                    }
                }
                if (lx_t != T_RP) f77_error("expected ) after arguments");
                else f77_tok();
            }
            if (!f77_actuals_order(u, -1, nm, addrs, lens, tys, aas, kws, &nargs, pss)) { f77_tfree_to(mk); ex_ty = TY_INT; return f77_iconst(0); }
            f77_actuals_final(addrs, aas, nargs, u, -1, pss);
            {
                int hx;
                hx = f77_host_extra(u);
                if (hx >= 0 && nargs < F77_MAX_ACTUALS) { addrs[nargs] = hx; lens[nargs] = -1; nargs = nargs + 1; }
            }
            f77_naa = aamk;
            rty = f77_urty_of(u);
            {
                /* fort370: the caller's type for the name, declared or
                 * implicit, is the definition's (fort370 issue 21).  The
                 * call takes the definition's, so the value was right
                 * here, but a compiler that compiles units apart reads
                 * it by the caller's, and gfortran refuses it: the
                 * program does not mean what it says. */
                int s;
                int ulog;
                int cty;
                int clog;
                /* looked up, not made: a symbol made here moved the frame */
                s = f77_sym_at(nm, f77_scope_base);
                if (s < 0 || !f77_sexternal[s]) f77_host_stf_check(nm);
                f77_pure_ref(u, nm);
                /* an internal or module procedure has an explicit
                 * interface (Fortran 90): its definition types the
                 * reference, and the caller declares nothing */
                if (f77_uhost[u] >= 0) goto typed;
                f77_need_type(s, nm);
                if (s >= 0) { cty = f77_sty[s]; clog = f77_slog[s]; }
                else {
                    cty = f77_implicit_ty(nm);
                    clog = (f77_imp_ready && nm[0] >= 'A' && nm[0] <= 'Z') ? f77_imp_log[nm[0] - 'A'] : 0;
                }
                ulog = f77_uentry_parent[u] >= 0 ? f77_urlog[f77_uentry_parent[u]] : f77_urlog[u];
                if (cty >= 0 && (cty != rty || (rty == TY_INT && clog != ulog))) {
                    char m[256];
                    sprintf(m, "%s is %s here but %s where it is defined (%s)", nm,
                            f77_tyname(cty, clog), f77_tyname(rty, ulog), lx_where_text(f77_uline[u]));
                    f77_error(m);
                }
            }
        typed:
            if (rty == TY_CHAR && f77_urlen[u] == F77_LEN_PEND && (f77_uhost[u] >= 0 || f77_urrank[u] > 0)) {
                /* an external one's caller declares its length; these
                 * have only the definition's, which is not read yet */
                char m[160];
                sprintf(m, "the result length of %s is not known where it is referenced", f77_uname[u]);
                f77_error(m);
                return f77_iconst(0);
            }
            if (f77_urrank[u] > 0) {
                if (f77_uhost[u] < 0) {
                    char m[200];
                    sprintf(m, "%s is array-valued: it needs an explicit interface", nm);
                    f77_error(m);
                }
                r = f77_afn_call(f77_ulink[u], f77_urrank[u], rty, f77_urlog[u], f77_urlen[u], addrs, lens, nargs);
                f77_tfree_to(mk);
                return r;
            }
            if (rty == TY_CHAR) {
                int rl;
                rl = f77_urlen[u];
                if (rl < 0) rl = f77_slen[f77_sym(nm)];
                r = f77_char_fcall(f77_ulink[u], rl, addrs, lens, nargs);
                f77_tfree_to(mk);
                return r;
            }
            if (rty == TY_DCPLX) {
                r = f77_dcx_fcall(f77_ulink[u], -1, addrs, lens, nargs);
                f77_tfree_to(mk);
                return r;
            }
            if (rty == TY_DERIVED) {
                r = f77_dt_fcall(f77_ulink[u], -1, addrs, lens, nargs,
                                 f77_urdt[u] ? f77_urdt[u] - 1 : f77_dt_find(f77_urtn[u]), f77_urtn[u]);
                f77_tfree_to(mk);
                return r;
            }
            if (f77_can_inline(u)) {
                /* Splice the body, then read its result variable. */
                int rs;
                rs = f77_inline_unit_body(u, addrs, nargs);
                f77_tfree_to(mk);
                if (rs >= 0) return f77_load_sym(rs);
                ex_ty = TY_INT;
                return f77_iconst(0);
            }
            cb = h_ncarg;
            nc = 0;
            ai = 0;
            while (ai < nargs) {
                f77_carg(addrs[ai], 0);
                nc = nc + 1;
                ai = ai + 1;
            }
            for (ai = 0; ai < nargs; ai++) {
                if (lens[ai] < 0) continue;
                f77_carg(lens[ai], 0);
                nc = nc + 1;
            }
            r = hi_emit(HI_CALL, rty == TY_DOUBLE ? TY_INT : rty == TY_CPLX ? TY_FLOAT : rty, -1, -1,
                        nc, f77_ulink[u]);
            h_cbase[r] = cb; f77_dtf_after(r);
            ex_ty = rty;
            ex_log = f77_urlog[u];
            f77_nar_note(r, f77_urnar[u]);
            if (rty == TY_DOUBLE)
                ex_hi = hi_emit(HI_CALLHI, TY_INT, r, -1, 0, NULL);
            else if (rty == TY_CPLX)
                ex_hi = hi_emit(HI_CALLHI, TY_FLOAT, r, -1, 0, NULL);
            f77_tfree_to(mk);
            return r;
        }
        s = f77_sym(nm);
        f77_tok();
        if (f77_sptr[s] && f77_srank[s] == 0) s = f77_ptr_deref(s);
        if (f77_sty[s] == TY_DERIVED && !f77_sexternal[s] && f77_sme[s] < 0 &&
            !(lx_t == T_LP && f77_srank[s] == 0 && !f77_desig_follows())) {
            /* a structure variable (a FUNCTION of a derived type is called below) */
            if (f77_desig_follows()) {
                s = f77_dt_desig(s);
                if (f77_sptr[s] && f77_srank[s] == 0) s = f77_ptr_deref(s);    /* a POINTER component's target */
            }
            else if (f77_srank[s] > 0 && f77_aex_k > 0) {
                /* an array of structures in an array expression */
                if (lx_t != T_LP) return f77_aex_elem(s, 1);
                if (f77_paren_has_colon()) return f77_aex_elem(s, 0);
            }
            if (f77_sty[s] == TY_DERIVED) return f77_dt_value(s);
        }
        if (f77_sty[s] == TY_CHAR && f77_srank[s] > 0 && f77_aex_k > 0 && !f77_sparam[s]) {
            if (lx_t != T_LP) return f77_aex_elem(s, 1);            /* a whole array's element */
            if (f77_paren_has_colon()) return f77_aex_elem(s, 0);   /* a section's element */
        }
        if (f77_sty[s] == TY_CHAR &&
            !(lx_t == T_LP && f77_srank[s] == 0 && !f77_paren_has_colon()))
            return f77_char_ref(s);
        if (f77_sparam[s]) {            /* named constant: fold in place */
            ex_ty = f77_sty[s];
            ex_log = f77_slog[s];
            if (ex_ty == TY_CPLX) { ex_hi = f77_rconst(f77_spdval2[s]); return f77_rconst(f77_spdval[s]); }
            if (ex_ty == TY_DCPLX) {
                int re; int rehi; int im; int imhi;
                re = f77_dconst(f77_spdval[s], &rehi);
                im = f77_dconst(f77_spdval2[s], &imhi);
                ex_hi = -1;
                return f77_dcx_make(re, rehi, im, imhi);
            }
            if (ex_ty == TY_DOUBLE) return f77_dconst(f77_spdval[s], &ex_hi);
            if (ex_ty == TY_FLOAT) return f77_rconst(f77_spdval[s]);
            return f77_iconst(f77_spival[s]);
        }
        if (f77_aex_k > 0 && lx_t == T_LP && f77_srank[s] > 0 && f77_sty[s] != TY_CHAR && f77_paren_has_colon())
            return f77_aex_elem(s, 0);           /* a section's element */
        if (lx_t == T_LP && f77_srank[s] > 0) {
            int addr;
            f77_tok();
            addr = f77_subscript_addr(s);
            v = f77_load_at(addr, f77_mty(s));
            ex_log = f77_slog[s];
            return v;
        }
        if (lx_t == T_LP) {
            /* Not an array and not a FUNCTION in this file: an
             * external function reference -- or a dummy procedure,
             * called through the address the caller passed. Leaving
             * the ( unconsumed used to drop the rest of the expression
             * (GitHub #20). */
            int cb;
            int nargs;
            int nc;
            int r;
            int addrs[F77_MAX_ACTUALS];
            int lens[F77_MAX_ACTUALS];
            int ai;
            int rty;
            int fptr;
            int mk;
            int tys[F77_MAX_ACTUALS];
            int dts[F77_MAX_ACTUALS];
            int aas[F77_MAX_ACTUALS];
            char kws[F77_MAX_ACTUALS][F77_MAX_NAME];
            int pss[F77_MAX_ACTUALS];
            int aamk;
            int me;
            char *cname;
            int rlog;
            int el;
            mk = f77_tfree_mark();
            aamk = f77_naa;
            fptr = (f77_sarg[s] && f77_srank[s] == 0) ? f77_sval[s] : -1;
            f77_need_type(s, nm);
            if (!f77_sexternal[s] && !f77_sarg[s]) f77_host_stf_check(nm);
            nargs = 0;
            el = f77_elem_ref(nm, 0);
            if (!el) f77_hoist_actuals();
            f77_tok();
            if (lx_t != T_RP) {
                for (;;) {
                    if (nargs < F77_MAX_ACTUALS) {
                        f77_kw_take(kws[nargs]);
                        addrs[nargs] = f77_actual(el); lens[nargs] = f77_act_len; tys[nargs] = f77_act_ty; aas[nargs] = f77_act_aa; pss[nargs] = f77_act_pslot;
                        dts[nargs] = f77_act_dt;
                    }
                    else f77_actual(el);
                    nargs = nargs + 1;
                    if (lx_t != T_COMMA) break;
                    f77_tok();
                }
            }
            if (lx_t != T_RP) f77_error("expected ) after arguments");
            else f77_tok();
            /* The type is the caller's declaration of the name (or the
             * implicit rule): INTEGER IRAND / CHARACTER*8 CDATE -- but a
             * USEd module procedure's is its own, and a generic's the
             * specific's its actuals pick. */
            rty = f77_sty[s];
            rlog = f77_slog[s];
            cname = strdup(nm);
            me = -1;
            if (f77_sme[s] >= 0) {
                int e;
                e = f77_sme[s];
                if (f77_me_kind[e] == F77_ME_GENERIC) { f77_gp_dts = dts; e = f77_generic_pick_kw(e, tys, kws, nargs > 64 ? 64 : nargs); f77_gp_dts = NULL; }
                if (e >= 0 && f77_me_pkind[e] != F77_UNIT_FUNC) { f77_error("a SUBROUTINE referenced as a FUNCTION"); e = -1; }
                if (e >= 0) { rty = f77_me_ty[e]; rlog = f77_me_log[e]; cname = f77_me_str[e]; }
                me = e;
            } else if (f77_slink[s]) cname = f77_slink[s];
            if (!f77_actuals_order(-1, fptr >= 0 ? -1 : me, nm, addrs, lens, tys, aas, kws, &nargs, pss)) {
                f77_tfree_to(mk); ex_ty = rty; ex_hi = -1; return f77_iconst(0);
            }
            f77_actuals_final(addrs, aas, nargs, -1, fptr >= 0 ? -1 : me, pss);
            f77_naa = aamk;
            if (me >= 0 && f77_me_rrank[me] > 0) {
                if (f77_sme[s] >= 0 && f77_me_kind[f77_sme[s]] == F77_ME_GENERIC && f77_afn_desc < 0) {
                    f77_error("an array-valued FUNCTION through a generic of scalar and array-valued ones is not supported yet");
                    ex_ty = rty; ex_hi = -1;
                    f77_tfree_to(mk);
                    return f77_iconst(0);
                }
                r = f77_afn_call(cname, f77_me_rrank[me], rty, rlog, 1, addrs, lens, nargs);
                f77_tfree_to(mk);
                return r;
            }
            if (rty == TY_DERIVED) {
                r = f77_dt_fcall(cname, fptr, addrs, lens, nargs, me >= 0 ? f77_me_ival[me] : f77_sdt[s], f77_sname[s]);
                f77_tfree_to(mk);
                return r;
            }
            if (rty == TY_CHAR || rty == TY_DCPLX) {
                r = rty == TY_CHAR ? f77_char_fcall(cname, me >= 0 ? f77_me_ival[me] : f77_slen[s], addrs, lens, nargs)
                                   : f77_dcx_fcall(cname, fptr, addrs, lens, nargs);
                f77_tfree_to(mk);
                return r;
            }
            cb = h_ncarg;
            nc = 0;
            ai = 0;
            while (ai < nargs) {
                f77_carg(addrs[ai], 0);
                nc = nc + 1;
                ai = ai + 1;
            }
            for (ai = 0; ai < nargs; ai++) {
                if (lens[ai] < 0) continue;
                f77_carg(lens[ai], 0);
                nc = nc + 1;
            }
            /* nm is this frame's buffer and hi_emit keeps the pointer:
             * the callee's name must outlive the parse (GitHub #20 --
             * the call came out as "EN", whatever the buffer held by
             * codegen time). */
            if (fptr >= 0)
                r = hi_emit(HI_CALLP, rty == TY_DOUBLE ? TY_INT : rty == TY_CPLX ? TY_FLOAT : rty, fptr, -1,
                            nc, NULL);
            else
                r = hi_emit(HI_CALL, rty == TY_DOUBLE ? TY_INT : rty == TY_CPLX ? TY_FLOAT : rty, -1, -1,
                            nc, cname);
            h_cbase[r] = cb; f77_dtf_after(r);
            ex_ty = rty;
            ex_log = rlog;
            ex_hi = -1;
            f77_nar_note(r, me >= 0 ? f77_me_nar[me] : f77_snar[s]);
            if (rty == TY_DOUBLE) ex_hi = hi_emit(HI_CALLHI, TY_INT, r, -1, 0, NULL);
            else if (rty == TY_CPLX) ex_hi = hi_emit(HI_CALLHI, TY_FLOAT, r, -1, 0, NULL);
            f77_tfree_to(mk);
            return r;
        }
        if (f77_srank[s] > 0 && f77_aex_k > 0 && f77_sty[s] != TY_CHAR)
            return f77_aex_elem(s, 1);           /* a whole array's element */
        if (f77_srank[s] > 0) {
            /* A whole array as an operand: F77 has none, and F90's array
             * expressions are milestone 3.  It had compiled, X = L giving
             * X a word of L's storage.  (An actual argument, an I/O list
             * item and a DATA name reach their own code, not this.) */
            f77_error("a whole array in an expression is not supported yet");
            ex_ty = f77_sty[s]; ex_hi = -1;
            return f77_iconst(0);
        }
        return f77_load_sym(s);
    }
    f77_error("bad expression");
    ex_ty = TY_INT;
    return f77_iconst(0);
}

/* ** is right-associative in F77.  An INTEGER exponent goes to the
 * runtime's binary-exponentiation helpers (f77_ipow / f77_rpow_i /
 * f77_dpow_i -- real calls, unlike the __fp64_* names the backend
 * inlines, so the arguments carry real ABI tags).  A real exponent
 * is pow / powf, by the libm names the DBT intercepts. */
/* An IF's condition, just evaluated, is a LOGICAL expression (11.5,
 * 11.6.1): IF (3**0 ** 1) and IF (KG 0) compiled, to a test for nonzero. */
static void f77_cond_is_logical(void) {
    if ((ex_ty != TY_INT || !ex_log) && !f77_nerr) f77_error("an IF's condition is a LOGICAL expression");
}
/* A unit, a record number or the like, just evaluated, is an INTEGER. */
static void f77_is_integer(char *what) {
    char m[96];
    if (ex_ty == TY_INT && !ex_log) return;
    sprintf(m, "%s is an INTEGER expression", what);
    if (!f77_nerr) f77_error(m);
}
/* An intrinsic operator's operands are of the kind it works on (7.1.2):
 * numbers for the arithmetic ones, LOGICALs for .NOT. .AND. .OR. .EQV.
 * .NEQV., and for the relationals numbers or CHARACTER, never LOGICAL.
 * `want` is 0 for numbers, 1 for LOGICALs, 2 for a relational's; y is
 * NULL for a unary operator.  A defined operation has had its chance
 * (f77_op_try1/2).  All of these compiled: 1 + 'A' added an address,
 * MIN('FOO', 'BAR') compared two. */
static int f77_opnd_is(int *x, int want) {
    int log;
    log = x[1] == TY_INT && x[5];
    if (x[1] == TY_DERIVED) return 1;             /* refused by name where it is used */
    if (want == 1) return log;
    if (log) return 0;
    return want == 2 || x[1] != TY_CHAR;
}
static void f77_opnd_check(int *x, int *y, int want) {
    int *bad;
    bad = !f77_opnd_is(x, want) ? x : y && !f77_opnd_is(y, want) ? y : NULL;
    if (!bad || f77_nerr) return;
    if (want == 1) f77_error("a logical operator's operand is not LOGICAL");
    else if (bad[1] == TY_CHAR) f77_error("an arithmetic operator's operand is CHARACTER");
    else if (want == 2) f77_error("a relational operator's operand is LOGICAL: .EQV. and .NEQV. compare those");
    else f77_error("an arithmetic operator's operand is LOGICAL");
}

static int f77_power(void) {
    int a;
    int b;
    int aty;
    int bty;
    int ahi;
    int cb;
    int r;
    int xo[F77_OPND_N];
    a = f77_primary();
    aty = ex_ty;
    ahi = ex_hi;
    F77_OPND(xo, a);
    if (lx_t == T_POWER) {
        int bhi; int yo[F77_OPND_N];
        f77_tok();
        b = f77_power();
        bty = ex_ty;
        bhi = ex_hi;
        F77_OPND(yo, b);
        if (f77_op_try2(T_POWER, xo, yo, &r)) return r;
        f77_opnd_check(xo, yo, 0);
        if (aty == TY_DCPLX || bty == TY_DCPLX ||
            (aty == TY_CPLX && bty == TY_DOUBLE) || (aty == TY_DOUBLE && bty == TY_CPLX)) {
            /* COMPLEX*16: z**n by binary exponentiation in libgfortran's
             * order, z**w as exp(w log z), both in the runtime */
            int out;
            int args[3];
            out = f77_dcx_temp();
            a = f77_cvt(a, &ahi, aty, TY_DCPLX);
            args[0] = f77_dcx_arg(out); args[1] = f77_dcx_arg(a);
            if (bty == TY_INT) {
                args[2] = b;
                f77_call_i("f77_zpow_i", 3, args);
            } else {
                b = f77_cvt(b, &bhi, bty, TY_DCPLX);
                args[2] = f77_dcx_arg(b);
                f77_call_i("f77_zpow_z", 3, args);
            }
            ex_ty = TY_DCPLX; ex_hi = -1;
            return f77_dcx_mark(out);
        }
        if (aty == TY_CPLX || bty == TY_CPLX) {
            /* z**n by repeated squaring, z**w as exp(w log z): both in
             * the runtime, which writes the pair to a frame temporary. */
            int out;
            int args[6];
            out = f77_char_temp(8);
            if (bty == TY_INT) {
                args[0] = out; args[1] = a; args[2] = ahi; args[3] = b;
                f77_call_i("f77_cpow_i", 4, args);
            } else {
                b = f77_cvt(b, &bhi, bty, TY_CPLX);
                args[0] = out; args[1] = a; args[2] = ahi; args[3] = b; args[4] = bhi;
                f77_call_i("f77_cpow_c", 5, args);
            }
            return f77_load_at(out, TY_CPLX);
        }
        if (bty != TY_INT) {
            /* Real exponent: pow / powf, by the libm names the DBT and
             * qemu intercept.  An INTEGER base promotes to the
             * exponent's type (F77: the result is real). */
            if (aty == TY_DOUBLE || bty == TY_DOUBLE) {
                a = f77_cvt(a, &ahi, aty, TY_DOUBLE);
                b = f77_cvt(b, &bhi, bty, TY_DOUBLE);
                ex_ty = TY_DOUBLE;
                return f77_libm_d2("pow", a, ahi, b, bhi, &ex_hi);
            }
            a = f77_cvt(a, &ahi, aty, TY_FLOAT);
            b = f77_cvt(b, &bhi, bty, TY_FLOAT);
            ex_ty = TY_FLOAT;
            return f77_libm_f2("powf", a, b);
        }
        cb = h_ncarg;
        if (aty == TY_DOUBLE) {
            f77_carg(a, 1);
            f77_carg(ahi, 2);
            f77_carg(b, 0);
            r = hi_emit(HI_CALL, TY_INT, -1, -1, 3, "f77_dpow_i");
            h_cbase[r] = cb; f77_dtf_after(r);
            ex_hi = hi_emit(HI_CALLHI, TY_INT, r, -1, 0, NULL);
            ex_ty = TY_DOUBLE;
            return r;
        }
        f77_carg(a, 0);
        f77_carg(b, 0);
        r = hi_emit(HI_CALL, aty == TY_FLOAT ? TY_FLOAT : TY_INT, -1, -1, 2,
                    aty == TY_FLOAT ? "f77_rpow_i" : "f77_ipow");
        h_cbase[r] = cb; f77_dtf_after(r);
        ex_ty = aty;
        return r;
    }
    ex_ty = aty;
    ex_hi = ahi;
    return a;
}

/* a op b, op T_PLUS T_MINUS T_STAR or T_SLASH, the operands balanced to
 * one type first: the result, its type in ex_ty and hi word in ex_hi.
 * What f77_term and f77_arith do for each operator, and the reductions
 * (SUM, PRODUCT, DOT_PRODUCT) for each element. */
/* Defined operators (Fortran 90 7.1.3, 12.3.2.1.1): INTERFACE OPERATOR(op)
 * is a generic named "OP:op" -- op an intrinsic operator's canonical
 * spelling (== for .EQ. ...) or a defined one's, .NAME. -- and an operator
 * with a structure operand, or a defined one, calls the specific its
 * operands' types and ranks pick (derived types compared too). */
static char *f77_op_name(int tok) {
    switch (tok) {
    case T_PLUS: return "+"; case T_MINUS: return "-"; case T_STAR: return "*"; case T_SLASH: return "/";
    case T_POWER: return "**"; case T_CONCAT: return "//";
    case T_EQ: return "=="; case T_NE: return "/="; case T_LT: return "<"; case T_LE: return "<=";
    case T_GT: return ">"; case T_GE: return ">=";
    case T_AND: return ".AND."; case T_OR: return ".OR."; case T_NOT: return ".NOT.";
    case T_EQV: return ".EQV."; case T_NEQV: return ".NEQV.";
    }
    return "?";
}
static int f77_call_i(char *name, int nargs, int *args);
static int f77_dt_fcall(char *name, int fptr, int *addrs, int *lens, int nargs, int dt, char *tname);
static int f77_char_fcall(char *name, int rlen, int *addrs, int *lens, int nargs);
static int f77_dcx_fcall(char *name, int fptr, int *addrs, int *lens, int nargs);
static int f77_me_find(int m, char *nm);
static int f77_mod_find(char *nm);
static int f77_mod_new(char *nm, int unit);
static int f77_me_new(int m, char *nm, int kind);

/* The generic of operator opn this unit sees, or -1. */
static int f77_op_generic(char *opn) {
    char nm[F77_MAX_NAME + 8];
    int s;
    sprintf(nm, "OP:%s", opn);
    s = f77_sym_find(nm);
    if (s < 0 || f77_sme[s] < 0 || f77_me_kind[f77_sme[s]] != F77_ME_GENERIC) return -1;
    return f77_sme[s];
}

/* A dummy's type from its type statement's text (f77_famd_tytext), *dt
 * a derived type's index, or -1 when the text says no type this can
 * tell (a kind it cannot evaluate). */
static int f77_tytext_kind(char *k) {
    int s;
    if (strncmp(k, "KIND=", 5) == 0) k = k + 5;
    if (lx_isdigit(*k)) return atoi(k);
    if (strncmp(k, "KIND(", 5) == 0) return strstr(k, "D") ? 8 : 4;
    s = f77_sym_find(k);
    if (s >= 0 && f77_sparam[s] && f77_sty[s] == TY_INT) return f77_spival[s];
    return -1;
}
static int f77_tytext_ty(char *t, int *dt) {
    char k[F77_MAX_NAME];
    int n; int kind;
    *dt = -1;
    k[0] = 0;
    {
        char *p;
        p = strchr(t, '(');
        if (p) {
            n = 0; p++;
            while (*p && *p != ')' && n < F77_MAX_NAME - 1) k[n++] = *p++;
            k[n] = 0;
        } else if ((p = strchr(t, '*')) != NULL) strcpy(k, p + 1);
    }
    if (strncmp(t, "TYPE(", 5) == 0) { *dt = f77_dt_find(k); return *dt >= 0 ? TY_DERIVED : -1; }
    if (strncmp(t, "DOUBLEPRECISION", 15) == 0) return TY_DOUBLE;
    if (strncmp(t, "DOUBLECOMPLEX", 13) == 0) return TY_DCPLX;
    if (strncmp(t, "CHARACTER", 9) == 0) return TY_CHAR;
    if (strncmp(t, "INTEGER", 7) == 0 || strncmp(t, "LOGICAL", 7) == 0) return TY_INT;
    kind = k[0] ? f77_tytext_kind(k) : 4;
    if (strncmp(t, "REAL", 4) == 0) return kind == 4 ? TY_FLOAT : kind == 8 ? TY_DOUBLE : -1;
    if (strncmp(t, "COMPLEX", 7) == 0) {
        if (t[7] == '*') return kind == 8 ? TY_CPLX : kind == 16 ? TY_DCPLX : -1;
        return kind == 4 ? TY_CPLX : kind == 8 ? TY_DCPLX : -1;
    }
    return -1;
}

/* A procedure of module m named nm that is not compiled yet -- the
 * module's own, being compiled, a sibling later in it or the procedure
 * in progress -- as an entity of a scratch table built from what the
 * scan saw of it (its dummies' types and ranks, its result), so that an
 * operator inside the module reaches it; -1 if there is none. */
static int f77_me_pending(int m, char *nm) {
    int v; int pm; int e; int q; int n;
    for (v = 0; v < f77_nunit; v++) {
        int h;
        h = f77_uhost[v];
        if (h < 0 || f77_ukind[h] != F77_UNIT_MODULE || strcmp(f77_uname[v], nm) != 0) continue;
        if (f77_mod_find(f77_uname[h]) == m) break;
    }
    if (v == f77_nunit) return -1;
    pm = f77_mod_find("@pending");
    if (pm < 0) pm = f77_mod_new("@pending", -1);
    if (pm < 0) return -1;
    e = f77_me_find(pm, f77_ulink[v]);
    if (e >= 0) return e;
    e = f77_me_new(pm, f77_ulink[v], F77_ME_PROC);
    if (e < 0) return -1;
    f77_me_str[e] = strdup(f77_ulink[v]);
    f77_me_pkind[e] = f77_ukind[v];
    f77_me_ty[e] = f77_ukind[v] == F77_UNIT_FUNC ? f77_urty[v] : TY_INT;
    f77_me_log[e] = f77_urlog[v];
    f77_me_rrank[e] = f77_ukind[v] == F77_UNIT_FUNC ? f77_urrank[v] : 0;
    f77_me_elem[e] = f77_uelem[v];
    f77_me_ival[e] = 0;
    if (f77_me_ty[e] == TY_DERIVED) f77_me_ival[e] = f77_dt_find(f77_urtn[v]);
    if (f77_me_ty[e] == TY_CHAR) f77_me_ival[e] = f77_urlen[v];
    if (f77_me_ty[e] == TY_CHAR && f77_urlen[v] == F77_LEN_PEND) {
        char m[160];
        sprintf(m, "the result length of %s is not known where it is referenced", f77_uname[v]);
        f77_error(m);
        f77_me_ival[e] = 1;
    }
    n = 0;
    for (q = 0; q < f77_nfamd; q++) {
        int ty; int dt; int rk;
        if (f77_famd_unit[q] != v) continue;
        if (n >= 16) break;
        dt = -1;
        if (f77_famd_tytext[q]) ty = f77_gty(f77_tytext_ty(f77_famd_tytext[q], &dt), strncmp(f77_famd_tytext[q], "LOGICAL", 7) == 0);
        else ty = f77_gty(f77_uimp_map[f77_uhost[v]][f77_famd_name[q][0] - 'A'], f77_uimp_log[f77_uhost[v]][f77_famd_name[q][0] - 'A']);
        if (ty < 0) ty = 15;                         /* untellable: matches nothing */
        rk = f77_famd_as[q] > 0 ? f77_famd_as[q] : f77_famd_rank[q];
        f77_me_argty[e][n] = ty + (rk > 0 ? 16 : 0) + (f77_famd_as[q] > 0 ? 256 * rk : 0) + 4096 * rk
                             + (f77_famd_opt[q] ? F77_ARG_OPT : 0) + (f77_famd_ptr[q] ? F77_ARG_PTR : 0);
        f77_me_argdt[e][n] = dt;
        {
            /* its name, for keywords */
            char *o; int l;
            o = f77_me_dnames[e];
            l = o ? (int)strlen(o) : 0;
            f77_me_dnames[e] = (char *)realloc(o, (size_t)l + strlen(f77_famd_name[q]) + 2);
            if (l) f77_me_dnames[e][l++] = ' ';
            strcpy(f77_me_dnames[e] + l, f77_famd_name[q]);
        }
        n = n + 1;
    }
    f77_me_nargs[e] = n;
    return e;
}

/* The next specific of a generic's list at *pp (advanced past it), its
 * name in nm: the entity of module home of that name, or of the module
 * an item NAME@m names (a generic merged from two modules' -- F90
 * 11.3.2: generics of one name from two USEs are one generic); -1 none. */
static int f77_gen_item(char **pp, int home, char *nm) {
    char *p; char *at; int k; int m; int e;
    p = *pp;
    k = 0;
    while (*p && *p != ' ' && k < F77_MAX_NAME - 1) nm[k++] = *p++;
    nm[k] = 0;
    while (*p == ' ') p++;
    *pp = p;
    m = home;
    at = strchr(nm, '@');
    if (at) { *at = 0; m = atoi(at + 1); }
    if (m < 0) return -1;
    e = f77_me_find(m, nm);
    if (e < 0) e = f77_me_pending(m, nm);
    return e;
}

/* The specific of generic g whose n dummies take operands of types ty[],
 * ranks rk[], derived types dt[]; -1 if none. */
static int f77_op_pick(int g, int n, int *ty, int *rk, int *dt) {
    char *p;
    p = f77_me_str[g];
    while (*p) {
        char nm[F77_MAX_NAME];
        int e; int a;
        e = f77_gen_item(&p, f77_me_home[g], nm);
        if (e < 0 || f77_me_kind[e] != F77_ME_PROC || f77_me_nargs[e] != n) continue;
        for (a = 0; a < n; a++) {
            int t;
            t = f77_me_argty[e][a];
            if ((t & F77_ARG_TY) != ty[a] || ((t >> 12) & 15) != rk[a]) break;
            if (ty[a] == TY_DERIVED && f77_me_argdt[e][a] != dt[a]) break;
        }
        if (a == n) return e;
    }
    return -1;
}

/* An operand as an actual argument: a structure's, a CHARACTER's, a
 * COMPLEX*16's address, or another value stored to a temporary (its
 * length, *len, -1 but a CHARACTER's). */
static int f77_op_actual(int v, int ty, int hi, int vlen, int *len) {
    int tmp;
    *len = -1;
    if (ty == TY_DERIVED || ty == TY_DCPLX) return f77_dcx_arg(v);
    if (ty == TY_CHAR) { *len = vlen; return v; }
    f77_frame = f77_frame + f77_tysize(ty);
    tmp = hi_emit(HI_ALLOCA, f77_aty(ty), -1, -1, 0 - f77_frame, NULL);
    f77_alloca_add(tmp, 0 - f77_frame);
    f77_store_at(tmp, ty, v, ty, hi);
    return tmp;
}

/* A call to FUNCTION e of module or interface table, its actuals
 * addresses, lens their hidden lengths (-1 none). */
static int f77_call_me(int e, int *addrs, int *lens, int nargs) {
    int rty; int cb; int nc; int ai; int r;
    rty = f77_me_ty[e];
    if (f77_me_pkind[e] != F77_UNIT_FUNC) { f77_error("an operator's procedure is a FUNCTION"); ex_ty = TY_INT; return f77_iconst(0); }
    if (f77_me_rrank[e] > 0) { f77_error("an operator's array-valued FUNCTION is not supported yet"); ex_ty = TY_INT; return f77_iconst(0); }
    if (rty == TY_DERIVED) return f77_dt_fcall(f77_me_str[e], -1, addrs, lens, nargs, f77_me_ival[e], f77_me_name[e]);
    if (rty == TY_CHAR) return f77_char_fcall(f77_me_str[e], f77_me_ival[e], addrs, lens, nargs);
    if (rty == TY_DCPLX) return f77_dcx_fcall(f77_me_str[e], -1, addrs, lens, nargs);
    cb = h_ncarg;
    nc = 0;
    for (ai = 0; ai < nargs; ai++) { f77_carg(addrs[ai], 0); nc = nc + 1; }
    for (ai = 0; ai < nargs; ai++) if (lens[ai] >= 0) { f77_carg(lens[ai], 0); nc = nc + 1; }
    r = hi_emit(HI_CALL, rty == TY_DOUBLE ? TY_INT : rty == TY_CPLX ? TY_FLOAT : rty, -1, -1, nc, f77_me_str[e]);
    h_cbase[r] = cb; f77_dtf_after(r);
    ex_ty = rty; ex_log = f77_me_log[e]; ex_hi = -1;
    if (rty == TY_DOUBLE) ex_hi = hi_emit(HI_CALLHI, TY_INT, r, -1, 0, NULL);
    else if (rty == TY_CPLX) ex_hi = hi_emit(HI_CALLHI, TY_FLOAT, r, -1, 0, NULL);
    return r;
}

/* Operator opn on n operands (F77_OPND): the specific its generic
 * picks, called -- or said, and a zero, when there is none.  Inside an
 * array expression's loops the operands are elements, and the specific
 * has to be ELEMENTAL. */
static int f77_op_apply(char *opn, int n, int *x, int *y) {
    int g; int e; int k; int ty[2]; int rk[2]; int dt[2]; int addrs[2]; int lens[2];
    char *why;
    for (k = 0; k < n; k++) {
        int *o;
        o = k == 0 ? x : y;
        ty[k] = f77_gty(o[1], o[5]); rk[k] = 0; dt[k] = o[4];
    }
    g = f77_op_generic(opn);
    e = g >= 0 ? f77_op_pick(g, n, ty, rk, dt) : -1;
    why = NULL;
    if (e < 0) why = "no OPERATOR(%s) here for these operands";
    else if (f77_aex_k > 0 && !f77_me_elem[e])       /* the operands here are elements (Fortran 95 12.7.2) */
        why = "a defined operation in an array expression needs an ELEMENTAL procedure";
    if (why) {
        char m[128];
        sprintf(m, why, opn);
        f77_error(m);
        ex_ty = TY_INT; ex_hi = -1; ex_log = 0;
        return f77_iconst(0);
    }
    for (k = 0; k < n; k++) {
        int *o;
        o = k == 0 ? x : y;
        addrs[k] = f77_op_actual(o[0], o[1], o[2], o[3], &lens[k]);
    }
    return f77_call_me(e, addrs, lens, n);
}

/* Defined assignment (F90 12.3.2.1.2).  The ASSIGNMENT(=) generic here,
 * -1 when there is none. */
static int f77_asg_generic(void) {
    int sy;
    sy = f77_sym_find("ASG:");
    return sy >= 0 && f77_sme[sy] >= 0 && f77_me_kind[f77_sme[sy]] == F77_ME_GENERIC ? f77_sme[sy] : -1;
}

/* Its specific for a target of type tty (f77_gty; tdt its derived type),
 * rank trk, and a value x (F77_OPND) of rank xrk; -1 when there is none. */
static int f77_asg_pick(int tty, int tdt, int trk, int *x, int xrk) {
    int g; int ty[2]; int rk[2]; int dt[2];
    g = f77_asg_generic();
    if (g < 0) return -1;
    ty[0] = tty; ty[1] = f77_gty(x[1], x[5]); rk[0] = trk; rk[1] = xrk; dt[0] = tdt; dt[1] = x[4];
    return f77_op_pick(g, 2, ty, rk, dt);
}

/* Specific e called on the target's address taddr (tlen a CHARACTER's
 * length) and the value x. */
/* A structure's value v of type dt as a value of its own, in a
 * temporary: what (S) is, and the right side of a defined assignment
 * (12.3.2.1.2: as if in parentheses).  Passed where it was, D = D gave
 * the procedure one object twice, and an INTENT(OUT) first argument's
 * default initialization was the value assigned.  A type with
 * ALLOCATABLE components stays where it is: its copy would own them. */
static int f77_dt_nalloc(int dt);
static void f77_copy_n(int dst, int src, int n);
static int f77_dt_own_value(int v, int dt) {
    int tmp;
    if (dt < 0 || f77_dt_nalloc(dt) != 0) return v;
    tmp = f77_char_temp(f77_dt_size[dt]);
    f77_copy_n(tmp, f77_dcx_arg(v), f77_iconst(f77_dt_size[dt]));
    return f77_dcx_mark(tmp);
}

static void f77_asg_call(int e, int taddr, int tty, int tlen, int *x) {
    int addrs[2]; int lens[2]; int cb; int nc; int k; int r;
    if (f77_me_pkind[e] != F77_UNIT_SUBR) { f77_error("an ASSIGNMENT(=)'s procedure is a SUBROUTINE"); return; }
    addrs[0] = taddr; lens[0] = tty == TY_CHAR ? tlen : -1;
    addrs[1] = f77_op_actual(x[1] == TY_DERIVED ? f77_dt_own_value(x[0], x[4]) : x[0], x[1], x[2], x[3], &lens[1]);
    cb = h_ncarg;
    nc = 0;
    for (k = 0; k < 2; k++) { f77_carg(addrs[k], 0); nc = nc + 1; }
    for (k = 0; k < 2; k++) if (lens[k] >= 0) { f77_carg(lens[k], 0); nc = nc + 1; }
    r = hi_emit(HI_CALL, TY_INT, -1, -1, nc, f77_me_str[e]);
    h_cbase[r] = cb; f77_dtf_after(r);
}

/* The defined assignment of x to a scalar of type tty at taddr: 1 when
 * there was one, else 0 and nothing done. */
static int f77_asg_try(int taddr, int tty, int tdt, int tlen, int *x) {
    int e;
    e = f77_asg_pick(tty, tdt, 0, x, 0);
    if (e < 0) return 0;
    f77_asg_call(e, taddr, tty, tlen, x);
    return 1;
}

/* Specific e's value for a numeric or LOGICAL variable of type ty: made
 * in a temporary, and loaded from it (ex_hi beside it). */
static int f77_asg_value(int e, int ty, int *x) {
    int tmp;
    f77_frame = f77_frame + f77_tysize(ty);
    tmp = hi_emit(HI_ALLOCA, f77_aty(ty), -1, -1, 0 - f77_frame, NULL);
    f77_alloca_add(tmp, 0 - f77_frame);
    f77_asg_call(e, tmp, ty, -1, x);
    return f77_load_at(tmp, ty);
}

/* Intrinsic operator tok on operands x and y (F77_OPND), one of them a
 * structure: its defined operation, 1 and *res; 0 when neither is. */
static int f77_op_try2(int tok, int *x, int *y, int *res) {
    if (x[1] != TY_DERIVED && y[1] != TY_DERIVED) return 0;
    *res = f77_op_apply(f77_op_name(tok), 2, x, y);
    return 1;
}
static int f77_op_try1(int tok, int *x, int *res) {
    if (x[1] != TY_DERIVED) return 0;
    *res = f77_op_apply(f77_op_name(tok), 1, x, NULL);
    return 1;
}

static int f77_binop(int op, int a, int aty, int ahi, int b, int bty, int bhi) {
    int rty;
    if (aty == TY_DERIVED || bty == TY_DERIVED) {
        f77_error("an operator on a structure needs one defined for its type (not supported yet)");
        ex_ty = TY_INT; ex_hi = -1; ex_log = 0;
        return f77_iconst(0);
    }
    rty = f77_balance(&a, &ahi, aty, &b, &bhi, bty);
    ex_log = 0;
    if (rty == TY_DCPLX) {
        ex_ty = rty; ex_hi = -1;
        return f77_dcx_binop(op, a, b);
    }
    if (rty == TY_CPLX) {
        int t1; int t2; int re; int im;
        if (op == T_PLUS || op == T_MINUS) {
            re = hi_emit(op == T_PLUS ? HI_FADD : HI_FSUB, TY_FLOAT, a, b, 0, NULL);
            im = hi_emit(op == T_PLUS ? HI_FADD : HI_FSUB, TY_FLOAT, ahi, bhi, 0, NULL);
        } else if (op == T_STAR) {
            /* (ar*br - ai*bi, ar*bi + ai*br) */
            t1 = hi_emit(HI_FMUL, TY_FLOAT, a, b, 0, NULL);
            t2 = hi_emit(HI_FMUL, TY_FLOAT, ahi, bhi, 0, NULL);
            re = hi_emit(HI_FSUB, TY_FLOAT, t1, t2, 0, NULL);
            t1 = hi_emit(HI_FMUL, TY_FLOAT, a, bhi, 0, NULL);
            t2 = hi_emit(HI_FMUL, TY_FLOAT, ahi, b, 0, NULL);
            im = hi_emit(HI_FADD, TY_FLOAT, t1, t2, 0, NULL);
        } else {
            /* in the runtime, in double (f77_cdiv): in float the
             * divisor's square overflowed past about 1.8E19 */
            int args[5];
            int out;
            out = f77_char_temp(8);
            args[0] = out; args[1] = a; args[2] = ahi; args[3] = b; args[4] = bhi;
            f77_call_i("f77_cdiv", 5, args);
            re = f77_load_at(out, TY_CPLX);
            im = ex_hi;
        }
        ex_ty = rty; ex_hi = im; ex_log = 0;
        return re;
    }
    if (rty == TY_DOUBLE) {
        int r; int rhi;
        r = f77_fp64_call2(op == T_PLUS ? "__fp64_add" : op == T_MINUS ? "__fp64_sub" :
                           op == T_STAR ? "__fp64_mul" : "__fp64_div", a, ahi, b, bhi, &rhi);
        ex_ty = rty; ex_hi = rhi; ex_log = 0;
        return r;
    }
    ex_ty = rty; ex_hi = -1;
    if (rty == TY_FLOAT)
        return hi_emit(op == T_PLUS ? HI_FADD : op == T_MINUS ? HI_FSUB : op == T_STAR ? HI_FMUL : HI_FDIV,
                       TY_FLOAT, a, b, 0, NULL);
    return hi_emit(op == T_PLUS ? HI_ADD : op == T_MINUS ? HI_SUB : op == T_STAR ? HI_MUL : HI_DIV,
                   TY_INT, a, b, 0, NULL);
}

static int f77_term(void) {
    int a; int b; int aty; int bty; int ahi; int bhi; int xo[F77_OPND_N]; int yo[F77_OPND_N];
    a = f77_power();
    aty = ex_ty; ahi = ex_hi;
    F77_OPND(xo, a);
    /* a '/' before ')' closes an array constructor (/ ... /), no division */
    while (lx_t == T_STAR || (lx_t == T_SLASH && !(lx_rp < lx_rpe && *lx_rp == ')'))) {
        int op;
        op = lx_t;
        f77_tok();
        b = f77_power();
        bty = ex_ty; bhi = ex_hi;
        F77_OPND(yo, b);
        if (!f77_op_try2(op, xo, yo, &a)) { f77_opnd_check(xo, yo, 0); a = f77_binop(op, a, aty, ahi, b, bty, bhi); }
        aty = ex_ty; ahi = ex_hi;
        F77_OPND(xo, a);
    }
    ex_ty = aty; ex_hi = ahi;
    if (aty == TY_DERIVED) ex_dt = xo[4];
    return a;
}

static int f77_arith(void) {
    int a; int b; int aty; int bty; int ahi; int bhi; int xo[F77_OPND_N]; int yo[F77_OPND_N];
    a = f77_term();
    aty = ex_ty; ahi = ex_hi;
    F77_OPND(xo, a);
    while (lx_t == T_PLUS || lx_t == T_MINUS) {
        int op;
        op = lx_t;
        f77_tok();
        b = f77_term();
        bty = ex_ty; bhi = ex_hi;
        F77_OPND(yo, b);
        if (!f77_op_try2(op, xo, yo, &a)) { f77_opnd_check(xo, yo, 0); a = f77_binop(op, a, aty, ahi, b, bty, bhi); }
        aty = ex_ty; ahi = ex_hi;
        F77_OPND(xo, a);
    }
    ex_ty = aty; ex_hi = ahi;
    if (aty == TY_DERIVED) ex_dt = xo[4];
    return a;
}

/* Relationals produce an integer 0/1.  The FP comparison set is only
 * FEQ/FLT/FLE, so >, >= and /= are built by swapping operands or
 * inverting the result. */
/* a // b: CHARACTER concatenation into a frame temporary.  Both
 * lengths must be known here (F77 allows an assumed-length operand
 * only on the right of an assignment, which this does not special-case). */
static int f77_concat(void) {
    int a; int b; int aty; int alen; int aclen; int bclen; int tmp; int t;
    int xo[F77_OPND_N]; int yo[F77_OPND_N];
    a = f77_arith();
    aty = ex_ty; alen = ex_len; aclen = ex_clen;
    F77_OPND(xo, a);
    while (lx_t == T_CONCAT) {
        f77_tok();
        b = f77_arith();
        F77_OPND(yo, b);
        if (f77_op_try2(T_CONCAT, xo, yo, &a)) {
            aty = ex_ty; alen = ex_len; aclen = ex_clen;
            F77_OPND(xo, a);
            continue;
        }
        if (aty != TY_CHAR || ex_ty != TY_CHAR) {
            f77_error("// needs CHARACTER operands");
            return a;
        }
        bclen = ex_clen;
        if (aclen < 0 || bclen < 0) {
            /* An assumed-length operand: the runtime builds the result
             * in its scratch ring and the length is a run-time sum. */
            int args[4];
            args[0] = a; args[1] = alen; args[2] = b; args[3] = ex_len;
            a = f77_call_i("f77_cat", 4, args);
            alen = hi_emit(HI_ADD, TY_INT, alen, ex_len, 0, NULL);
            aclen = -1;
            continue;
        }
        tmp = f77_char_temp(aclen + bclen);
        f77_char_assign(tmp, f77_iconst(aclen), a, alen);
        t = hi_emit(HI_ADDI, HL_ADDR_TY, tmp, -1, aclen, NULL);
        f77_char_assign(t, f77_iconst(bclen), b, ex_len);
        a = tmp;
        aclen = aclen + bclen;
        alen = f77_iconst(aclen);
    }
    ex_ty = aty; ex_len = alen; ex_clen = aclen;
    if (aty == TY_CHAR) ex_hi = -1;
    if (aty == TY_DERIVED) { ex_dt = xo[4]; ex_hi = -1; }
    return a;
}

static int f77_relat(void) {
    int a; int b; int aty; int bty; int rty; int op; int r; int ahi; int bhi;
    int alen; int xo[F77_OPND_N]; int yo[F77_OPND_N];
    a = f77_concat();
    aty = ex_ty; ahi = ex_hi; alen = ex_len;
    F77_OPND(xo, a);
    if (lx_t == T_EQ || lx_t == T_NE || lx_t == T_LT ||
        lx_t == T_LE || lx_t == T_GT || lx_t == T_GE) {
        op = lx_t;
        f77_tok();
        b = f77_concat();
        bty = ex_ty; bhi = ex_hi;
        F77_OPND(yo, b);
        if (f77_op_try2(op, xo, yo, &r)) return r;
        f77_opnd_check(xo, yo, 2);
        ex_log = 1;
        if (aty == TY_CHAR || bty == TY_CHAR) {
            int args[4];
            if (aty != bty) { f77_error("CHARACTER compared with a numeric"); ex_ty = TY_INT; return f77_iconst(0); }
            args[0] = a; args[1] = alen; args[2] = b; args[3] = ex_len;
            r = f77_call_i("f77_strcmp", 4, args);
            ex_ty = TY_INT; ex_hi = -1;
            if (op == T_EQ) return hi_emit(HI_SEQ, TY_INT, r, f77_iconst(0), 0, NULL);
            if (op == T_NE) return hi_emit(HI_SNE, TY_INT, r, f77_iconst(0), 0, NULL);
            if (op == T_LT) return hi_emit(HI_SLT, TY_INT, r, f77_iconst(0), 0, NULL);
            if (op == T_LE) return hi_emit(HI_SLE, TY_INT, r, f77_iconst(0), 0, NULL);
            if (op == T_GT) return hi_emit(HI_SGT, TY_INT, r, f77_iconst(0), 0, NULL);
            return hi_emit(HI_SGE, TY_INT, r, f77_iconst(0), 0, NULL);
        }
        rty = f77_balance(&a, &ahi, aty, &b, &bhi, bty);
        ex_ty = TY_INT;
        ex_log = 1;
        if (rty == TY_DCPLX) {
            int ar; int arh; int ai; int aih; int br; int brh; int bi; int bih;
            int e1; int e2;
            if (op != T_EQ && op != T_NE) { f77_error("COMPLEX operands allow only .EQ. and .NE."); return f77_iconst(0); }
            ar = f77_dcx_part(a, 0, &arh); ai = f77_dcx_part(a, 1, &aih);
            br = f77_dcx_part(b, 0, &brh); bi = f77_dcx_part(b, 1, &bih);
            e1 = f77_fp64_call2("__fp64_eq", ar, arh, br, brh, NULL);
            e2 = f77_fp64_call2("__fp64_eq", ai, aih, bi, bih, NULL);
            r = hi_emit(HI_AND, TY_INT, e1, e2, 0, NULL);
            if (op == T_NE) r = hi_emit(HI_NOT, TY_INT, r, -1, 0, NULL);
            return r;
        }
        if (rty == TY_CPLX) {
            int e1; int e2;
            if (op != T_EQ && op != T_NE) { f77_error("COMPLEX operands allow only .EQ. and .NE."); return f77_iconst(0); }
            e1 = hi_emit(HI_FEQ, TY_INT, a, b, 0, NULL);
            e2 = hi_emit(HI_FEQ, TY_INT, ahi, bhi, 0, NULL);
            r = hi_emit(HI_AND, TY_INT, e1, e2, 0, NULL);
            if (op == T_NE) r = hi_emit(HI_NOT, TY_INT, r, -1, 0, NULL);
            return r;
        }
        if (rty == TY_DOUBLE) {
            /* Only eq/lt/le exist; the rest come from swapping the
             * operands or inverting the result. */
            if (op == T_EQ) return f77_fp64_call2("__fp64_eq", a, ahi, b, bhi, NULL);
            if (op == T_NE) {
                r = f77_fp64_call2("__fp64_eq", a, ahi, b, bhi, NULL);
                return hi_emit(HI_NOT, TY_INT, r, -1, 0, NULL);
            }
            if (op == T_LT) return f77_fp64_call2("__fp64_lt", a, ahi, b, bhi, NULL);
            if (op == T_LE) return f77_fp64_call2("__fp64_le", a, ahi, b, bhi, NULL);
            if (op == T_GT) return f77_fp64_call2("__fp64_lt", b, bhi, a, ahi, NULL);
            return f77_fp64_call2("__fp64_le", b, bhi, a, ahi, NULL);
        }
        if (rty == TY_FLOAT) {
            if (op == T_EQ) return hi_emit(HI_FEQ, TY_INT, a, b, 0, NULL);
            if (op == T_NE) {
                r = hi_emit(HI_FEQ, TY_INT, a, b, 0, NULL);
                return hi_emit(HI_NOT, TY_INT, r, -1, 0, NULL);
            }
            if (op == T_LT) return hi_emit(HI_FLT, TY_INT, a, b, 0, NULL);
            if (op == T_LE) return hi_emit(HI_FLE, TY_INT, a, b, 0, NULL);
            if (op == T_GT) return hi_emit(HI_FLT, TY_INT, b, a, 0, NULL);
            return hi_emit(HI_FLE, TY_INT, b, a, 0, NULL);
        }
        if (op == T_EQ) return hi_emit(HI_SEQ, TY_INT, a, b, 0, NULL);
        if (op == T_NE) return hi_emit(HI_SNE, TY_INT, a, b, 0, NULL);
        if (op == T_LT) return hi_emit(HI_SLT, TY_INT, a, b, 0, NULL);
        if (op == T_LE) return hi_emit(HI_SLE, TY_INT, a, b, 0, NULL);
        if (op == T_GT) return hi_emit(HI_SGT, TY_INT, a, b, 0, NULL);
        return hi_emit(HI_SGE, TY_INT, a, b, 0, NULL);
    }
    ex_ty = aty; ex_hi = ahi;
    if (aty == TY_DERIVED) ex_dt = xo[4];
    return a;
}

static int f77_not(void) {
    int v; int xo[F77_OPND_N]; int r;
    if (lx_t == T_NOT) {
        f77_tok();
        v = f77_not();
        F77_OPND(xo, v);
        if (f77_op_try1(T_NOT, xo, &r)) return r;
        f77_opnd_check(xo, NULL, 1);
        ex_ty = TY_INT;
        ex_log = 1;
        return hi_emit(HI_NOT, TY_INT, v, -1, 0, NULL);
    }
    return f77_relat();
}

static int f77_and(void) {
    int a;
    int b; int xo[F77_OPND_N]; int yo[F77_OPND_N];
    a = f77_not();
    while (lx_t == T_AND) {
        F77_OPND(xo, a);
        f77_tok();
        b = f77_not();
        F77_OPND(yo, b);
        if (f77_op_try2(T_AND, xo, yo, &a)) continue;
        f77_opnd_check(xo, yo, 1);
        a = hi_emit(HI_AND, TY_INT, a, b, 0, NULL);
        ex_ty = TY_INT;
        ex_log = 1;
    }
    return a;
}

static int f77_or(void) {
    int a;
    int b; int xo[F77_OPND_N]; int yo[F77_OPND_N];
    a = f77_and();
    while (lx_t == T_OR) {
        F77_OPND(xo, a);
        f77_tok();
        b = f77_and();
        F77_OPND(yo, b);
        if (f77_op_try2(T_OR, xo, yo, &a)) continue;
        f77_opnd_check(xo, yo, 1);
        a = hi_emit(HI_OR, TY_INT, a, b, 0, NULL);
        ex_ty = TY_INT;
        ex_log = 1;
    }
    return a;
}

static int f77_expr_eqv(void) {
    int a;
    int b; int xo[F77_OPND_N]; int yo[F77_OPND_N];
    a = f77_or();
    while (lx_t == T_EQV || lx_t == T_NEQV) {
        int op;
        op = lx_t;
        F77_OPND(xo, a);
        f77_tok();
        b = f77_or();
        F77_OPND(yo, b);
        if (f77_op_try2(op, xo, yo, &a)) continue;
        f77_opnd_check(xo, yo, 1);
        a = hi_emit(HI_XOR, TY_INT, a, b, 0, NULL);
        if (op == T_EQV) a = hi_emit(HI_NOT, TY_INT, a, -1, 0, NULL);
        ex_ty = TY_INT;
        ex_log = 1;
    }
    return a;
}

/* A defined operator's operation, .NAME. on n operands (F77_OPND). */
static int f77_op_defined(char *nm, int n, int *x, int *y) {
    char opn[F77_MAX_NAME + 4];
    sprintf(opn, ".%s.", nm);
    return f77_op_apply(opn, n, x, y);
}

/* An expression (F90 7.1.1.7): a defined binary operator binds loosest. */
static int f77_expr(void) {
    int a; int b; int xo[F77_OPND_N]; int yo[F77_OPND_N];
    a = f77_expr_eqv();
    while (lx_t == T_DOTOP) {
        char nm[F77_MAX_NAME];
        strcpy(nm, lex_name);
        F77_OPND(xo, a);
        f77_tok();
        b = f77_expr_eqv();
        F77_OPND(yo, b);
        a = f77_op_defined(nm, 2, xo, yo);
    }
    return a;
}

/* --- statement classification --------------------------------------- */

#define S_ASSIGN   1
#define S_IF_BLOCK 2
#define S_IF_LOGIC 3
#define S_DO       4
#define S_KEYWORD  5

/* Does the statement text start with `kw`?  Returns the length matched,
 * or 0.  Blanks are already squeezed, so this is a plain prefix test. */
static int f77_starts(char *kw) {
    int n;
    n = (int)strlen(kw);
    if (lx_stmt_len < n) return 0;
    if (strncmp(lx_stmt, kw, n) != 0) return 0;
    return n;
}

/* The unit terminator is the statement END, exactly. A prefix match
 * swallows ENDIF/ENDFILE and was the slice2 vacuous-pass bug; the
 * inliner still had the prefix form. */
/* END, or Fortran 90's END SUBROUTINE [name], END FUNCTION [name], END
 * PROGRAM [name], END BLOCK DATA [name].  Not ENDDO, ENDIF or ENDFILE: the
 * word after END must be a unit's, and only a name may follow it. */
/* CONTAINS (Fortran 90): the end of its unit's body; procedures follow. */
static int f77_is_contains(void) { return lx_stmt_len == 8 && strncmp(lx_stmt, "CONTAINS", 8) == 0; }

static int f77_is_unit_end(void) {
    static const char *kinds[] = { "SUBROUTINE", "FUNCTION", "PROGRAM", "BLOCKDATA", "MODULE", 0 };
    int k;
    int i;
    if (!f77_starts("END")) return 0;
    if (lx_stmt_len == 3) return 1;
    for (k = 0; kinds[k]; k++) {
        int n;
        n = (int)strlen(kinds[k]);
        if (strncmp(lx_stmt + 3, kinds[k], n) != 0) continue;
        for (i = 3 + n; i < lx_stmt_len; i++)
            if (!lx_isalpha(lx_stmt[i]) && !lx_isdigit(lx_stmt[i]) && lx_stmt[i] != '_') return 0;
        return 1;
    }
    return 0;
}

/* Offset of the first `c` at paren depth zero, or -1.  Character
 * constants are skipped so a quoted '=' or ',' cannot fool the
 * classifier. */
/* Is the '=' at i an assignment's (or a keyword's, or DO's) -- not part of
 * Fortran 90's == /= <= >=?  The text scanners that find a statement's
 * shape by its '=' ask this. */
static int f77_eq_is_assign(int i) {
    char b;
    if (i < 0 || i >= lx_stmt_len || lx_stmt[i] != '=') return 0;
    if (i + 1 < lx_stmt_len && lx_stmt[i + 1] == '=') return 0;
    if (i + 1 < lx_stmt_len && lx_stmt[i + 1] == '>') return 0;     /* => (a USE rename) */
    b = i > 0 ? lx_stmt[i - 1] : 0;
    return !(b == '=' || b == '/' || b == '<' || b == '>');
}

static int f77_toplevel(int c, int from) {
    int i;
    int depth;
    i = from;
    depth = 0;
    while (i < lx_stmt_len) {
        if (lx_stmt[i] == '\'') {
            i = i + 1;
            while (i < lx_stmt_len && lx_stmt[i] != '\'') i = i + 1;
            i = i + 1;
            continue;
        }
        if (lx_stmt[i] == '(') depth = depth + 1;
        else if (lx_stmt[i] == ')') depth = depth - 1;
        else if (depth == 0 && lx_stmt[i] == c && (c != '=' || f77_eq_is_assign(i))) return i;
        i = i + 1;
    }
    return -1;
}

/* Offset just past the parenthesised group starting at `open`. */
static int f77_match_paren(int open) {
    int i;
    int depth;
    i = open;
    depth = 0;
    while (i < lx_stmt_len) {
        if (lx_stmt[i] == '\'') {
            i = i + 1;
            while (i < lx_stmt_len && lx_stmt[i] != '\'') i = i + 1;
        } else if (lx_stmt[i] == '(') depth = depth + 1;
        else if (lx_stmt[i] == ')') {
            depth = depth - 1;
            if (depth == 0) return i + 1;
        }
        i = i + 1;
    }
    return lx_stmt_len;
}

static int f77_if_tail;   /* offset of what follows IF(...) */
static int f77_do_body;   /* offset of the DO control text */

/* FORALL (header) [assignment] (Fortran 95 7.5.4): the offset past the
 * header of a statement that begins one -- the statement's end for the
 * construct, the assignment's start for the FORALL statement -- or 0.
 * An array named FORALL keeps its elements, as WHERE's does. */
static int f77_forall_tail(void) {
    int s; int after;
    if (!f77_starts("FORALL(")) return 0;
    s = f77_sym_find("FORALL");
    if (s >= 0 && f77_srank[s] > 0) return 0;
    after = f77_match_paren(6);
    if (after == lx_stmt_len || lx_isalpha(lx_stmt[after])) return after;
    return 0;
}

static int f77_classify(void) {
    int eq;
    int after;

    if (f77_starts("IF(")) {
        after = f77_match_paren(2);
        f77_if_tail = after;
        if (after >= lx_stmt_len) return S_KEYWORD;      /* malformed */
        if (strncmp(lx_stmt + after, "THEN", 4) == 0 && after + 4 == lx_stmt_len)
            return S_IF_BLOCK;
        if (f77_eq_is_assign(after)) return S_ASSIGN;    /* array element IF(..) */
        return S_IF_LOGIC;
    }

    /* WHERE (mask) [assignment]: the mask's ')' followed by the end of
     * the statement or by a name -- WHERE(I) = 3 is an array named WHERE */
    if (f77_starts("WHERE(")) {
        int ws;
        ws = f77_sym_find("WHERE");
        after = f77_match_paren(5);
        if (!(ws >= 0 && f77_srank[ws] > 0) &&
            (after == lx_stmt_len || (after < lx_stmt_len && lx_isalpha(lx_stmt[after])))) {
            f77_if_tail = after;
            return S_KEYWORD;
        }
    }
    if (f77_forall_tail()) return S_KEYWORD;

    if (f77_starts("DO")) {
        eq = f77_toplevel('=', 2);
        if (eq >= 0 && f77_toplevel(',', eq + 1) >= 0) {
            f77_do_body = 2;
            return S_DO;
        }
    }

    /* A top-level :: is a Fortran 90 declaration, whatever follows it --
     * INTEGER :: K = 3 has an '=' but is no assignment. */
    {
        int c;
        c = f77_toplevel(':', 0);
        if (c >= 0 && c + 1 < lx_stmt_len && lx_stmt[c + 1] == ':') return S_KEYWORD;
    }
    /* an assignment's '=', not a USE rename's => (nor == or /=) */
    eq = f77_toplevel('=', 0);
    while (eq >= 0 && !f77_eq_is_assign(eq)) eq = f77_toplevel('=', eq + 1);
    if (eq >= 0) return S_ASSIGN;
    return S_KEYWORD;
}

/* What a labelled DO may not end on (F77 11.10, F90 8.1.4.1.2), the
 * statement of class cls at the scanner: its name for the message, or
 * 0.  A logical IF may end one, its statement a GO TO or not. */
static const char *f77_do_term_bad(int cls) {
    if (cls == S_IF_BLOCK) return "a block IF";
    if (cls == S_DO) return "a DO";
    if (cls == S_IF_LOGIC)
        return f77_if_tail < lx_stmt_len && lx_isdigit(lx_stmt[f77_if_tail]) ? "an arithmetic IF" : 0;
    if (cls != S_KEYWORD) return 0;
    if (f77_starts("GOTO") && !f77_starts("GOTO(")) return "a GO TO";
    if (f77_starts("RETURN")) return "RETURN";
    if (f77_starts("STOP")) return "STOP";
    if (f77_starts("EXIT")) return "EXIT";
    if (f77_starts("CYCLE")) return "CYCLE";
    if (f77_starts("ELSE")) return "ELSE";
    if (f77_starts("SELECTCASE") || f77_starts("CASE")) return "SELECT CASE";
    if (f77_starts("WHERE(") && f77_if_tail == lx_stmt_len) return "a WHERE construct";
    if (f77_forall_tail() == lx_stmt_len) return "a FORALL construct";
    if (f77_starts("DOWHILE") || (f77_starts("DO") && !f77_starts("DOUBLE"))) return "a DO";
    if (f77_starts("ENDIF")) return "END IF";
    if (f77_starts("END") && !f77_starts("ENDDO") && !f77_starts("ENDFILE")) return "END";
    return 0;
}

/* --- statements ------------------------------------------------------ */

static int f77_stop_code;    /* value for the trailing RET */
static int f77_cur_blk_live; /* 0 once the current block has terminated */

/* Re-point the token scanner at an offset inside the statement. */
static void f77_scan_from(int off) {
    lx_rp = lx_stmt + off;
    lx_rpe = lx_stmt + lx_stmt_len;
    lx_rcs = f77_lexer_start;
    lx_ract = 0;
    lx_rts = 0;
    lx_rte = 0;
    f77_tok();
}

static void f77_store_sym(int s, int v, int vty, int vhi) {
    f77_sstored[s] = 1;
    if (f77_snar[s]) { f77_store_at(f77_sval[s], f77_mty(s), v, vty, vhi); return; }
    v = f77_cvt(v, &vhi, vty, f77_sty[s]);
    if (f77_sty[s] == TY_DOUBLE || f77_sty[s] == TY_CPLX) {
        int addr4;
        hi_emit(HI_STORE, TY_INT, f77_sval[s], v, 0, NULL);
        addr4 = hi_emit(HI_ADDI, HL_ADDR_TY, f77_sval[s], -1, 4, NULL);
        hi_emit(HI_STORE, TY_INT, addr4, vhi, 0, NULL);
        return;
    }
    hi_emit(HI_STORE, f77_sty[s], f77_sval[s], v, 0, NULL);
}

/* Start a new block and make it current. */
static void f77_begin_blk(int b) {
    hl_switch_block(b);
    f77_cur_blk_live = 1;
    f77_nk = 0;
    f77_kblk = b;
}

static void f77_goto_blk(int b) {
    if (f77_cur_blk_live) hi_emit(HI_BR, TY_VOID, -1, -1, b, NULL);
    f77_cur_blk_live = 0;
}

/* --- array sections (Fortran 90) ------------------------------------
 *
 * A section's subscripts: per dimension a scalar or a triplet
 * [lo]:[hi][:stride], the bounds defaulting to the declared ones.  Its
 * elements are reached by loops the front end generates, one per triplet,
 * through f77_elem_addr -- no new HIR.  Milestone 1 has the section as the
 * target of a scalar and as the argument of a rank-1 reduction (MAXLOC,
 * MINLOC, MAXVAL, MINVAL); array expressions are milestone 3's. */

/* A frame INTEGER temporary (a loop's index or trip count: promoted). */
static int f77_int_temp(void) {
    int t;
    f77_frame = f77_frame + 4;
    t = hi_emit(HI_ALLOCA, TY_INT, -1, -1, 0 - f77_frame, NULL);
    f77_alloca_add(t, 0 - f77_frame);
    return t;
}

/* A counted loop: idx from lo by st, MAX((hi-lo+st)/st, 0) times, as a
 * DO loop.  f77_loop_begin leaves the body's block current; the body
 * reads the index with hi_emit(HI_LOAD, TY_INT, l->idx, ...). */
typedef struct { int idx; int trip; int st; int body; int exit; } F77Loop;

static void f77_loop_begin(F77Loop *l, int lo, int hi, int st) {
    int t;
    int c;
    l->idx = f77_int_temp();
    l->trip = f77_int_temp();
    l->st = st;
    l->body = hir_new_block();
    l->exit = hir_new_block();
    hi_emit(HI_STORE, TY_INT, l->idx, lo, 0, NULL);
    t = hi_emit(HI_SUB, TY_INT, hi, lo, 0, NULL);
    t = hi_emit(HI_ADD, TY_INT, t, st, 0, NULL);
    t = hi_emit(HI_DIV, TY_INT, t, st, 0, NULL);
    hi_emit(HI_STORE, TY_INT, l->trip, t, 0, NULL);
    c = hi_emit(HI_SGT, TY_INT, t, f77_iconst(0), 0, NULL);
    hi_emit(HI_BRC, TY_VOID, c, l->body, l->exit, NULL);
    f77_cur_blk_live = 0;
    f77_begin_blk(l->body);
}

static void f77_loop_end(F77Loop *l) {
    int v;
    int c;
    if (f77_cur_blk_live) {
        v = hi_emit(HI_LOAD, TY_INT, l->idx, -1, 0, NULL);
        v = hi_emit(HI_ADD, TY_INT, v, l->st, 0, NULL);
        hi_emit(HI_STORE, TY_INT, l->idx, v, 0, NULL);
        v = hi_emit(HI_LOAD, TY_INT, l->trip, -1, 0, NULL);
        v = hi_emit(HI_ADDI, TY_INT, v, -1, -1, NULL);
        hi_emit(HI_STORE, TY_INT, l->trip, v, 0, NULL);
        c = hi_emit(HI_SGT, TY_INT, v, f77_iconst(0), 0, NULL);
        hi_emit(HI_BRC, TY_VOID, c, l->body, l->exit, NULL);
    }
    f77_cur_blk_live = 0;
    f77_begin_blk(l->exit);
}

/* A dimension's declared lower and upper bounds as INTEGER values; -1 for
 * the upper of an assumed-size (*) dimension. */
static void f77_dim_bounds(int s, int k, int *lo, int *hi) {
    int ext;
    if (f77_shidden[s] && (f77_shext[s][k] >= 0 || (f77_shcount[s] >= 0 && f77_srank[s] == 1))) {
        /* a hidden array's extent known when it was made (a constructor's
         * values counted as they were parsed): the one its descriptor
         * holds, as a constant */
        *lo = f77_iconst(1);
        *hi = f77_iconst(f77_shext[s][k] >= 0 ? f77_shext[s][k] : f77_shcount[s]);
        return;
    }
    if (f77_sashape[s] && f77_sptr[s]) {
        /* a pointer: its lower bound is its descriptor's too */
        *lo = f77_desc_load(s, 4 + 8 * f77_srank[s] + 4 * k);
        *hi = hi_emit(HI_ADD, TY_INT, *lo, f77_desc_load(s, 4 + 8 * k), 0, NULL);
        *hi = hi_emit(HI_ADDI, TY_INT, *hi, -1, -1, NULL);
        return;
    }
    if (f77_sashape[s]) {
        *lo = f77_iconst(f77_slo[s][k]);
        *hi = hi_emit(HI_ADDI, TY_INT, f77_desc_load(s, 4 + 8 * k), -1, f77_slo[s][k] - 1, NULL);
        return;
    }
    if (f77_salloc[s]) {
        *lo = f77_desc_load(s, 4 + 8 * k);
        *hi = hi_emit(HI_ADD, TY_INT, *lo, f77_desc_load(s, 8 + 8 * k), 0, NULL);
        *hi = hi_emit(HI_ADDI, TY_INT, *hi, -1, -1, NULL);
        return;
    }
    *lo = f77_slov[s][k] >= 0 ? f77_slov[s][k] : f77_iconst(f77_slo[s][k]);
    if (k == f77_srank[s] - 1 && f77_sassz[s]) { *hi = -1; return; }
    ext = f77_sextv[s][k] >= 0 ? f77_sextv[s][k] : f77_iconst(f77_sext[s][k]);
    *hi = hi_emit(HI_ADD, TY_INT, *lo, ext, 0, NULL);
    *hi = hi_emit(HI_ADDI, TY_INT, *hi, -1, -1, NULL);
}

/* Vector subscripts (F90 6.2.2.3.2): a section's subscript that is a
 * rank-1 INTEGER array -- a variable, a section of one, a constructor
 * the hoist made one -- has, as a triplet would, an extent (the vector's)
 * and a lower bound, here a value of its own that says which vector; the
 * element its p-th position (from 0) names is the vector's (f77_sec_at).
 * Every user of a section's bounds goes through f77_sec_at, or refuses a
 * vector (f77_sec_has_vec). */
#define F77_MAX_VEC 64
static int f77_vec_lo[F77_MAX_VEC];      /* the marker value */
static int f77_vec_sym[F77_MAX_VEC];
static int f77_vec_vlo[F77_MAX_VEC];     /* the vector's first position and stride, in its own subscripts */
static int f77_vec_vst[F77_MAX_VEC];
static int f77_vec_n;
static int f77_vec_find(int lo) {
    int k;
    for (k = 0; k < F77_MAX_VEC && k < f77_vec_n; k++) if (f77_vec_lo[k] == lo) return k;
    return -1;
}
static int f77_elem_addr(int s, int *subs, int nsub);
static int f77_extent(int lo, int hi, int st);
/* The subscript at position c (from 0) of a section's dimension whose
 * lower bound is lo, stride st. */
static int f77_sec_at(int lo, int st, int c) {
    int v; int sub;
    v = lo >= 0 ? f77_vec_find(lo) : -1;
    if (v < 0) return hi_emit(HI_ADD, TY_INT, lo, hi_emit(HI_MUL, TY_INT, c, st, 0, NULL), 0, NULL);
    sub = hi_emit(HI_ADD, TY_INT, f77_vec_vlo[v], hi_emit(HI_MUL, TY_INT, c, f77_vec_vst[v], 0, NULL), 0, NULL);
    return f77_load_at(f77_elem_addr(f77_vec_sym[v], &sub, 1), TY_INT);
}
/* ... from a loop that runs lo..hi by st: its variable's value i. */
static int f77_sec_loopv(int lo, int i) {
    if (lo < 0 || f77_vec_find(lo) < 0) return i;
    return f77_sec_at(lo, f77_iconst(1), hi_emit(HI_ADDI, TY_INT, i, -1, -1, NULL));
}
static int f77_sec_has_vec(int *lo, int *trip, int rank) {
    int k;
    for (k = 0; k < rank; k++) if (trip[k] && f77_vec_find(lo[k]) >= 0) return 1;
    return 0;
}

/* The subscripts of a section, lx_t just past its '(' and the ')' eaten:
 * per dimension a scalar (trip[k] 0, idx[k] its value) or a triplet
 * (trip[k] 1, lo/hi/st[k]).  Returns the number of triplets, -1 on error. */
static int f77_sec_full[F77_MAX_RANK];  /* per dimension: the triplet was a bare ':' */
static int f77_section_subs(int s, int *idx, int *trip, int *lo, int *hi, int *st) {
    int k;
    int nt;
    nt = 0;
    for (k = 0; ; k++) {
        if (k >= f77_srank[s]) { f77_error("wrong number of subscripts"); return -1; }
        trip[k] = 0;
        idx[k] = -1;
        f77_sec_full[k] = lx_t == T_COLON;
        if (lx_t == T_NAME && f77_text_is_vecsub((int)(lx_rts - lx_stmt))) {
            /* a vector subscript */
            int vs; int vlo; int vst; int n; int v;
            vs = f77_sym(lex_name);
            f77_tok();
            if (lx_t == T_LP) {
                int i2[F77_MAX_RANK]; int t2[F77_MAX_RANK]; int l2[F77_MAX_RANK]; int h2[F77_MAX_RANK]; int s2[F77_MAX_RANK];
                f77_tok();
                if (f77_section_subs(vs, i2, t2, l2, h2, s2) != 1) return -1;
                if (f77_vec_find(l2[0]) >= 0) { f77_error("a vector subscript with a vector subscript of its own is not supported"); return -1; }
                vlo = l2[0]; vst = s2[0]; n = f77_extent(l2[0], h2[0], s2[0]);
            } else {
                int dl; int dh;
                f77_dim_bounds(vs, 0, &dl, &dh);
                if (dh < 0) { f77_error("an assumed-size array as a vector subscript"); return -1; }
                vlo = dl; vst = f77_iconst(1); n = f77_extent(dl, dh, f77_iconst(1));
            }
            if (f77_vec_n >= F77_MAX_VEC) { f77_error("too many vector subscripts in one statement"); return -1; }
            v = f77_vec_n;
            f77_vec_n = f77_vec_n + 1;
            f77_vec_lo[v] = hi_emit(HI_ADDI, TY_INT, f77_iconst(1), -1, 0, NULL);   /* 1, a value of its own */
            f77_vec_sym[v] = vs; f77_vec_vlo[v] = vlo; f77_vec_vst[v] = vst;
            trip[k] = 1;
            nt = nt + 1;
            lo[k] = f77_vec_lo[v];
            hi[k] = n;
            st[k] = f77_iconst(1);
            f77_sec_full[k] = 0;
            if (lx_t != T_COMMA) break;
            f77_tok();
            continue;
        }
        if (lx_t != T_COLON) {
            idx[k] = f77_expr();
            idx[k] = f77_cvt(idx[k], &ex_hi, ex_ty, TY_INT);
        }
        if (lx_t == T_COLON) {
            int dlo;
            int dhi;
            trip[k] = 1;
            nt = nt + 1;
            f77_dim_bounds(s, k, &dlo, &dhi);
            lo[k] = idx[k] >= 0 ? idx[k] : dlo;   /* [lo]: */
            f77_tok();                          /* : */
            if (lx_t != T_COMMA && lx_t != T_RP) f77_sec_full[k] = 0;
            if (lx_t != T_COLON && lx_t != T_COMMA && lx_t != T_RP) {
                hi[k] = f77_expr();
                hi[k] = f77_cvt(hi[k], &ex_hi, ex_ty, TY_INT);
            } else {
                if (dhi < 0) { f77_error("the last dimension of an assumed-size array needs an upper bound in a section"); return -1; }
                hi[k] = dhi;
            }
            st[k] = f77_iconst(1);
            if (lx_t == T_COLON) {
                f77_tok();
                st[k] = f77_expr();
                st[k] = f77_cvt(st[k], &ex_hi, ex_ty, TY_INT);
            }
        }
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
    if (lx_t != T_RP) { f77_error("expected ) after section subscripts"); return -1; }
    f77_tok();
    if (k + 1 != f77_srank[s]) { f77_error("wrong number of subscripts"); return -1; }
    return nt;
}

/* Is nm, referenced as a function, an intrinsic that is not elemental:
 * a reduction, an inquiry, an array-valued one?  Its value is a scalar
 * (or refused), and its arguments are its own, not operands of the array
 * expression around it. */
static int f77_nonelem_intrinsic(char *nm) {
    static const char *ne[] = { "SUM", "PRODUCT", "MAXVAL", "MINVAL", "MAXLOC", "MINLOC", "COUNT",
                                "ANY", "ALL", "DOT_PRODUCT", "SIZE", "LBOUND", "UBOUND", "SHAPE",
                                "MATMUL", "TRANSPOSE", "RESHAPE", "SPREAD", "PACK", "UNPACK",
                                "CSHIFT", "EOSHIFT", "TRANSFER", "ALLOCATED", "PRESENT", "LEN", "REPEAT", 0 };
    int i;
    for (i = 0; ne[i]; i++) if (strcmp(ne[i], nm) == 0) return 1;
    return f77_is_inquiry(nm);
}

/* The first operand of an array expression in the text [from, to): an
 * array named whole, or a section (an array subscripted with a ':' at
 * its own level; a CHARACTER one's substring follows its subscripts) -- in an element's subscripts too, a vector
 * subscript, whose shape is the element's.  Not in the arguments of a
 * function other than an elemental intrinsic: those
 * are the function's, and its value is one scalar.  The array's symbol,
 * and *at the offset of its name; -1 when there is none.  Text-level, as
 * the classifier is. */
/* Does the '.' at text offset d close a dot operator, an intrinsic one,
 * .TRUE. or .FALSE., or a defined operator?  It does when letters and
 * then a '.' come before it, and that '.' does not itself close one: in
 * A.EQ.B.X.C the letters B are an operand's, X an operator's. */
static int f77_dot_closes(int d) {
    int j;
    j = d - 1;
    while (j >= 0 && lx_isalpha(lx_stmt[j])) j = j - 1;
    if (j < 0 || lx_stmt[j] != '.' || j == d - 1) return 0;
    return !f77_dot_closes(j);
}

/* Does a name start at text offset i, a letter, of text that begins at
 * from?  Not inside another name or a number, nor a dot operator's
 * letters; after a dot operator it does: .NOT.K and A.AND.B name K and B
 * (they had not been seen as operands, nor as the target in
 * L(2:3) = .NOT. L(1:2)). */
static int f77_name_starts(int i, int from) {
    int c;
    if (i == from) return 1;
    c = lx_stmt[i - 1];
    if (lx_isalpha(c) || lx_isdigit(c) || c == '_' || c == '%') return 0;    /* % : a component's */
    if (c != '.') return 1;
    return f77_dot_closes(i - 1);
}

/* Is nm, referenced with arguments, an ELEMENTAL procedure (Fortran 95
 * 12.7)?  Resolved as the reference will be: a dummy, an array or a
 * statement function of the name is that; a unit of this file unless an
 * interface body describes it; else a USEd procedure or an interface
 * body's, a generic when all its specifics are.  Its arguments are then
 * operands of the array expression around the reference, and the
 * reference is made once for each element. */
static int f77_generic_all(int g, int elem);
static int f77_elemental_name(char *nm) {
    int sy; int u; int e;
    sy = f77_sym_find(nm);
    if (sy >= 0 && (f77_sarg[sy] || f77_srank[sy] > 0)) return 0;
    if (f77_stf_find(nm) >= 0) return 0;
    u = f77_find_func(nm);
    if (u < 0) u = f77_find_unit(nm);
    if (u >= 0 && f77_assoc_var(nm)) u = -1;
    if (u >= 0 && sy >= 0 && f77_sme[sy] >= 0 && f77_me_iface[f77_sme[sy]]) u = -1;
    if (u >= 0) return f77_uelem[u];
    if (sy < 0 || f77_sme[sy] < 0) return 0;
    e = f77_sme[sy];
    if (f77_me_kind[e] == F77_ME_GENERIC) return f77_generic_all(e, 1);
    return f77_me_kind[e] == F77_ME_PROC && f77_me_elem[e];
}

static int f77_aex_first(int from, int to, int *at) {
    int i;
    i = from;
    while (i < to) {
        if (lx_stmt[i] == '\'') {
            i = i + 1;
            while (i < to && lx_stmt[i] != '\'') i = i + 1;
            i = i + 1;
            continue;
        }
        if (lx_isalpha(lx_stmt[i]) && f77_name_starts(i, from)) {
            char nm[F77_MAX_NAME];
            int n;
            int b;
            int sy;
            int paren;
            b = i;
            n = 0;
            while (i < to && (lx_isalpha(lx_stmt[i]) || lx_isdigit(lx_stmt[i]) || lx_stmt[i] == '_')) {
                if (n < F77_MAX_NAME - 1) nm[n++] = lx_stmt[i];
                i = i + 1;
            }
            nm[n] = 0;
            paren = i < to && lx_stmt[i] == '(';
            sy = f77_sym_find(nm);
            if (sy >= 0 && f77_srank[sy] > 0 && !f77_sparam[sy]) {
                if (!paren) { *at = b; return sy; }            /* a whole array */
                if (f77_paren_has_colon_at(i)) { *at = b; return sy; }   /* a section, vector subscripts too */
                i = f77_match_paren(i);                    /* an element: its subscripts scalars */
                continue;
            }
            if (paren && !f77_elemental_name(nm)) {
                int in;
                in = IN_NONE;
                if (!(sy >= 0 && (f77_sty[sy] == TY_CHAR || f77_sarg[sy] || f77_sexternal[sy])) &&
                    f77_find_func(nm) < 0 && f77_stf_find(nm) < 0)
                    in = f77_intrinsic(nm);
                if (in == IN_NONE || f77_nonelem_intrinsic(nm)) i = f77_match_paren(i);
            }
            continue;
        }
        i = i + 1;
    }
    return -1;
}

/* Does the statement text from `from` hold an array expression's operand? */
static int f77_text_has_array_expr(int from) {
    int at;
    return f77_aex_first(from, lx_stmt_len, &at) >= 0;
}

/* Does the statement text from `from` name `nm` as a whole word? */
static int f77_text_names(int from, char *nm) {
    int i;
    int n;
    n = (int)strlen(nm);
    i = from;
    while (i < lx_stmt_len) {
        if (lx_stmt[i] == '\'') {
            i = i + 1;
            while (i < lx_stmt_len && lx_stmt[i] != '\'') i = i + 1;
            i = i + 1;
            continue;
        }
        if (lx_isalpha(lx_stmt[i])) {
            int b;
            b = i;
            while (i < lx_stmt_len && (lx_isalpha(lx_stmt[i]) || lx_isdigit(lx_stmt[i]) || lx_stmt[i] == '_')) i = i + 1;
            if (i - b == n && strncmp(lx_stmt + b, nm, n) == 0 && f77_name_starts(b, 0)) return 1;
            continue;
        }
        i = i + 1;
    }
    return 0;
}

/* Is s in an EQUIVALENCE? */
static int f77_eq_member(int s) {
    int q;
    for (q = 0; q < f77_eq_n; q++)
        if (f77_eq_sa[q] == s || f77_eq_sb[q] == s) return 1;
    return 0;
}

/* Do the letters [b, e) between two dots name an intrinsic operator or a
 * logical constant? */
static int f77_dot_intrinsic(int b, int e) {
    static const char *in[] = { "EQ", "NE", "LT", "LE", "GT", "GE", "AND", "OR", "NOT", "EQV", "NEQV", "TRUE", "FALSE", 0 };
    int i;
    for (i = 0; in[i]; i++)
        if ((int)strlen(in[i]) == e - b && strncmp(lx_stmt + b, in[i], e - b) == 0) return 1;
    return 0;
}

/* May the value in the statement text from `from` change while an
 * assignment to s stores its elements?  F90 7.5.1.5 has the whole value
 * evaluated before any of it is stored, so a value that may waits in a
 * temporary.  Asked of the text, and generously, a wrong yes costing a
 * copy: it names s; it names a structure -- s may be a component of it or
 * the target of one of its pointers, and an operator on it a function;
 * s is a POINTER or a TARGET, or is reached through a pointer or a
 * structure, and it names a POINTER or a TARGET; both are in
 * EQUIVALENCEs; or it references a function that is not an intrinsic, or
 * a defined operator, either of which may read s.  (All of these but the
 * first had gone unseen: A(2:6) = P(1:5) with P => A stored A(1)
 * everywhere, and so did X%A(2:6) = X%A(1:5), whose target's name is no
 * name.)  Asked before f77_hoist rewrites the text: a designator through
 * a structure becomes a hidden array there, a view of the same storage.
 * A hidden target is such a view, over an array of structures.
 *
 * f77_overlap_scan asks it of the text [from, to), told whether s is
 * reached that way (via).  A FORALL's assignment (f77_fa_body) asks it
 * too, of a statement no hoist has touched and so with s the variable the
 * text names: there a structure of another name is s only through a
 * pointer -- or under an operator, which may be a function, when the
 * scope defines any (dtany) -- and the designator the statement stores
 * to, its first own characters, names in the value the one element this
 * turn of the FORALL stores, which no other turn may. */
static int f77_own_copy(int i, int own) {
    int c;
    if (i < own || i + own > lx_stmt_len || strncmp(lx_stmt + i, lx_stmt, (size_t)own) != 0) return 0;
    c = i + own < lx_stmt_len ? lx_stmt[i + own] : 0;
    if (lx_isalpha(c) || lx_isdigit(c) || c == '%') return 0;      /* more of a name, or of the designator */
    return c != '(' || lx_stmt[own - 1] == ')';                    /* an element's substring is the element's */
}
static int f77_overlap_scan(int from, int to, int s, int via, int own, int dtany) {
    int i; int eqv;
    eqv = f77_eq_member(s);
    i = from;
    while (i < to) {
        if (lx_stmt[i] == '\'') {
            i = i + 1;
            while (i < lx_stmt_len && lx_stmt[i] != '\'') i = i + 1;
            i = i + 1;
            continue;
        }
        if (lx_stmt[i] == '.' && i + 1 < lx_stmt_len && lx_isalpha(lx_stmt[i + 1])) {
            int e;
            e = i + 1;
            while (e < lx_stmt_len && lx_isalpha(lx_stmt[e])) e = e + 1;
            if (e < lx_stmt_len && lx_stmt[e] == '.' && f77_dot_closes(e)) {
                if (!f77_dot_intrinsic(i + 1, e)) return 1;
                i = e + 1;
                continue;
            }
        }
        if (lx_isalpha(lx_stmt[i]) && f77_name_starts(i, from)) {
            char nm[F77_MAX_NAME];
            int n; int sy; int paren;
            if (own > 0 && f77_own_copy(i, own)) { i = i + own; continue; }
            n = 0;
            while (i < lx_stmt_len && (lx_isalpha(lx_stmt[i]) || lx_isdigit(lx_stmt[i]) || lx_stmt[i] == '_')) {
                if (n < F77_MAX_NAME - 1) nm[n++] = lx_stmt[i];
                i = i + 1;
            }
            nm[n] = 0;
            paren = i < lx_stmt_len && lx_stmt[i] == '(';
            sy = f77_sym_find(nm);
            if (sy >= 0 && sy == s) return 1;
            if (sy >= 0 && f77_sty[sy] == TY_DERIVED && (via || dtany)) return 1;
            if (sy >= 0 && via && (f77_sptr[sy] || f77_starg[sy])) return 1;
            if (sy >= 0 && eqv && f77_eq_member(sy)) return 1;
            if (!paren || (sy >= 0 && f77_srank[sy] > 0)) continue;
            /* NAME( that is no array: a CHARACTER variable's substring, an
             * intrinsic, or a function */
            if (f77_find_func(nm) >= 0 || f77_stf_find(nm) >= 0) return 1;
            if (sy >= 0 && (f77_sarg[sy] || f77_sexternal[sy] || f77_sme[sy] >= 0)) {
                if (f77_sty[sy] == TY_CHAR && f77_sarg[sy] && !f77_sexternal[sy]) continue;    /* a dummy's substring */
                return 1;
            }
            if (sy >= 0 && f77_sty[sy] == TY_CHAR) continue;
            if (f77_intrinsic(nm) == IN_NONE) return 1;
            continue;
        }
        i = i + 1;
    }
    return 0;
}
static int f77_asg_overlap(int from, int s) {
    return f77_overlap_scan(from, lx_stmt_len, s,
                            f77_sptr[s] || f77_starg[s] || f77_shidden[s] || f77_sname[s][0] == '%', 0, 1);
}

/* An array operand of an array expression, at the loops' current counts
 * (f77_aex_cnt): a section (lx_t at its '('), its t-th triplet at lo +
 * count[t]*stride, or a whole array (whole), dimension d at its lower bound
 * + count[d].  Its rank must be the expression's. */
static int f77_hconst(int v, int *out);
static int f77_extent(int lo, int hi, int st);
/* Does an operand's extent e along the loops' dimension j agree with the
 * loops'?  Checked when both are constants, as gfortran checks them. */
static int f77_aex_conforms(int j, int e) {
    int a; int b;
    if (j < 8 && f77_aex_ext[j] >= 0 && f77_hconst(e, &a) && f77_hconst(f77_aex_ext[j], &b) && a != b) {
        f77_error("the shapes in an array expression do not conform");
        return 0;
    }
    return 1;
}

/* The address of the current element of array s, named whole or as a
 * section whose '(' is the current token; -1 on error. */
static int f77_aex_elem_addr(int s, int whole) {
    int idx[F77_MAX_RANK]; int trip[F77_MAX_RANK];
    int lo[F77_MAX_RANK]; int hi[F77_MAX_RANK]; int st[F77_MAX_RANK];
    int cur[F77_MAX_RANK];
    int k;
    int t;
    int nt;
    if (whole) {
        if (f77_srank[s] != f77_aex_k) { f77_error("the shapes in an array expression do not conform"); return -1; }
        for (k = 0; k < f77_srank[s]; k++) {
            int dlo;
            int dhi;
            f77_dim_bounds(s, k, &dlo, &dhi);
            if (dhi >= 0 && !f77_aex_conforms(k, f77_extent(dlo, dhi, f77_iconst(1)))) return -1;
            cur[k] = hi_emit(HI_ADD, TY_INT, dlo, f77_aex_cnt[k], 0, NULL);
        }
    } else {
        f77_tok();                                   /* ( */
        nt = f77_section_subs(s, idx, trip, lo, hi, st);
        if (nt < 0) return -1;
        if (nt != f77_aex_k) { f77_error("the shapes in an array expression do not conform"); return -1; }
        t = 0;
        for (k = 0; k < f77_srank[s]; k++)
            if (trip[k] && !f77_aex_conforms(t++, f77_extent(lo[k], hi[k], st[k]))) return -1;
        t = 0;
        for (k = 0; k < f77_srank[s]; k++) {
            if (trip[k]) {
                cur[k] = f77_sec_at(lo[k], st[k], f77_aex_cnt[t]);
                t = t + 1;
            } else {
                cur[k] = idx[k];
            }
        }
    }
    return f77_elem_addr(s, cur, f77_srank[s]);
}

static int f77_aex_elem(int s, int whole) {
    int v;
    v = f77_aex_elem_addr(s, whole);
    if (v < 0) return f77_iconst(0);
    if (f77_sty[s] == TY_DERIVED) {
        /* a structure element is its address */
        ex_ty = TY_DERIVED; ex_dt = f77_sdt[s]; ex_hi = -1; ex_log = 0;
        return f77_dcx_mark(hi_emit(HI_ADDI, HL_ADDR_TY, v, -1, 0, NULL));
    }
    if (f77_sty[s] == TY_CHAR) {
        /* a CHARACTER element is its address, and a substring of it may
         * follow: C(:)(2:3) */
        int lenv; int clen;
        lenv = f77_char_lenv(s, &clen);
        ex_log = 0;
        if (lx_t == T_LP) return f77_substring(v, lenv, clen);
        ex_ty = TY_CHAR; ex_hi = -1; ex_len = lenv; ex_clen = clen;
        return v;
    }
    v = f77_load_at(v, f77_mty(s));
    ex_log = f77_slog[s];
    return v;
}

static int f77_extent(int lo, int hi, int st);

/* An array assignment's value has the target's kind: CHARACTER for a
 * CHARACTER array, numeric or LOGICAL for the rest. */
/* A structure array's value is a structure of its type. */
static int f77_aa_dt_ok(int s, int vty, int vdt) {
    if ((f77_sty[s] == TY_DERIVED) != (vty == TY_DERIVED) || (vty == TY_DERIVED && vdt != f77_sdt[s])) {
        f77_error("a value of another type for an array of structures");
        return 0;
    }
    return 1;
}

static int f77_aa_value_ok(int isch, int vty) {
    if (isch && vty != TY_CHAR) { f77_error("a CHARACTER array needs a CHARACTER value"); return 0; }
    if (!isch && vty == TY_CHAR) { f77_error("a CHARACTER value for a numeric array"); return 0; }
    return 1;
}

/* The byte offset in an array assignment's temporary of the element the
 * counts reach, count[0] fastest, each element esz bytes (an HIR value). */
static int f77_aa_tmp_off(int *cnt, int *ext, int nt, int esz) {
    int off;
    int j;
    off = cnt[nt - 1];
    for (j = nt - 2; j >= 0; j--) {
        off = hi_emit(HI_MUL, TY_INT, off, ext[j], 0, NULL);
        off = hi_emit(HI_ADD, TY_INT, off, cnt[j], 0, NULL);
    }
    return hi_emit(HI_MUL, TY_INT, off, esz, 0, NULL);
}

/* The address of the target element the counts reach: dimension tdim[j]
 * at lo + cnt[j]*st, the others at their scalar subscripts. */
static int f77_aa_target(int s, int *idx, int *tdim, int *lo, int *st, int *cnt, int nt) {
    int cur[F77_MAX_RANK];
    int k;
    int j;
    for (k = 0; k < f77_srank[s]; k++) cur[k] = idx[k];
    for (j = 0; j < nt; j++)
        cur[tdim[j]] = f77_sec_at(lo[tdim[j]], st[tdim[j]], cnt[j]);
    return f77_elem_addr(s, cur, f77_srank[s]);
}

/* Store v to the target element at addr.  A CHARACTER array's: v is an
 * address, vty its length, copied blank-padded into dlen bytes doff in
 * (doff -1: from the start). */
static void f77_aa_store(int s, int addr, int doff, int dlen, int v, int vty, int vhi) {
    if (f77_sty[s] == TY_DERIVED) {
        /* a structure: its bytes */
        f77_copy_n(addr, f77_dcx_arg(v), f77_iconst(f77_esize(s)));
        return;
    }
    if (f77_sty[s] == TY_CHAR) {
        if (doff >= 0) addr = hi_emit(HI_ADD, HL_ADDR_TY, addr, doff, 0, NULL);
        f77_char_assign(addr, dlen, v, vty);
        return;
    }
    f77_store_at(addr, f77_mty(s), v, vty, vhi);
}

/* The defined assignment of a value x (F77_OPND; its rank xrk) to the
 * elements of array s, a target of rank nt: an ELEMENTAL specific
 * (Fortran 95 12.3.2.1.2), called for each element; -1 when the
 * assignment is intrinsic -- a specific of scalars that is not ELEMENTAL
 * is not an array's -- and -2, said, for what is not supported. */
static int f77_aa_defined(int s, int nt, int *x, int xrk) {
    int e; int ty; int dt;
    ty = f77_sty[s];
    if (ty != TY_DERIVED && x[1] != TY_DERIVED) return -1;
    dt = ty == TY_DERIVED ? f77_sdt[s] : -1;
    if (f77_asg_pick(f77_sym_gty(s), dt, nt, x, xrk) >= 0) {
        f77_error("a defined assignment whose procedure takes arrays is not supported");
        return -2;
    }
    e = f77_asg_pick(f77_sym_gty(s), dt, 0, x, 0);
    if (e < 0 || !f77_me_elem[e]) return -1;
    return e;
}

/* A value that waits (f77_asg_overlap) waits as itself when a defined
 * assignment's procedure is to have it: its bytes (an HIR value); the
 * value x put at addr; and x made the value found at addr.  A CHARACTER
 * value's length waits too, in lslot. */
static int f77_opnd_size(int *x) {
    if (x[1] == TY_CHAR) return x[3];
    return f77_iconst(x[1] == TY_DERIVED ? f77_dt_size[x[4]] : f77_tysize(x[1]));
}
static void f77_opnd_put(int addr, int *x, int lslot) {
    if (x[1] == TY_CHAR) {
        f77_copy_n(addr, x[0], x[3]);
        if (lslot >= 0) hi_emit(HI_STORE, TY_INT, lslot, x[3], 0, NULL);
    } else if (x[1] == TY_DERIVED) {
        f77_copy_n(addr, f77_dcx_arg(x[0]), f77_opnd_size(x));
    } else {
        f77_store_at(addr, x[1], x[0], x[1], x[2]);
    }
}
static void f77_opnd_take(int addr, int *x) {
    if (x[1] == TY_CHAR || x[1] == TY_DERIVED) { x[0] = addr; return; }
    ex_hi = -1;
    x[0] = f77_load_at(addr, x[1]);
    x[2] = ex_hi;
}

/* n bytes of the heap for a statement's own use, and given back. */
static int f77_tmp_bytes(int n) {
    int args[3];
    args[0] = f77_iconst(0); args[1] = n; args[2] = f77_iconst(0);
    return f77_call_i("f77_allocate", 3, args);
}
static void f77_tmp_free(int at) {
    int args[1];
    args[0] = at;
    f77_call_i("f77_dealloc_auto", 1, args);
}

/* The temporary an array assignment's values wait in: nel elements of
 * esz bytes, made when the first value is there -- a defined
 * assignment's value has no size before -- and its address kept in
 * slot, 0 until then. */
static int f77_aa_tmp(int slot, int nel, int esz) {
    int b_new; int b_have;
    b_new = hir_new_block();
    b_have = hir_new_block();
    hi_emit(HI_BRC, TY_VOID, hi_emit(HI_LOAD, HL_ADDR_TY, slot, -1, 0, NULL), b_have, b_new, NULL);
    f77_cur_blk_live = 0;
    f77_begin_blk(b_new);
    hi_emit(HI_STORE, HL_ADDR_TY, slot, f77_tmp_bytes(hi_emit(HI_MUL, TY_INT, nel, esz, 0, NULL)), 0, NULL);
    f77_goto_blk(b_have);
    f77_begin_blk(b_have);
    return hi_emit(HI_LOAD, HL_ADDR_TY, slot, -1, 0, NULL);
}

/* Specific e called for the target element at addr (f77_aa_store's
 * doff and dlen). */
static void f77_aa_defined_store(int e, int s, int addr, int doff, int dlen, int *x) {
    int ty; int v;
    ty = f77_sty[s];
    if (ty == TY_DERIVED) { f77_asg_call(e, addr, ty, -1, x); return; }
    if (ty == TY_CHAR) {
        if (doff >= 0) addr = hi_emit(HI_ADD, HL_ADDR_TY, addr, doff, 0, NULL);
        f77_asg_call(e, addr, ty, dlen, x);
        return;
    }
    v = f77_asg_value(e, ty, x);
    f77_store_at(addr, f77_mty(s), v, ty, ex_hi);
}

/* An array constructor (/ v, v, ... /) as the whole right side of an
 * array assignment (Fortran 90), the target of rank 1 (one triplet).
 * Each value is stored as it is parsed, at a running position, to the
 * target's next element; a value may be an implied-DO (v, ..., I = m1,
 * m2 [, m3]), nested as deep as I/O's.  The values agree in type (F90
 * 4.5).  A constructor whose values storing them could change -- X =
 * (/ X(2), X(1) /) -- does not come here: the hoist evaluates it first,
 * as F90's evaluate-then-assign has it. */
static int f77_acon_s;
static int f77_acon_rank;
static int f77_acon_idx[F77_MAX_RANK];
static int f77_acon_tdim;
static int f77_acon_lo;
static int f77_acon_st;
static int f77_acon_pos;
static int f77_acon_ty0;
static int f77_acon_nerr;     /* the errors there were before the constructor: one refused value is enough */
static int f77_acon_n;        /* values parsed; -1 once an implied-DO makes it dynamic */
static int f77_acon_dlen;     /* a CHARACTER target: its elements' length (HIR) */
static int f77_acon_doff;     /* and the target substring's offset, or -1 */
static int f77_acon_clen0;    /* the first value's constant length, -1 unknown, -2 none yet */

static void f77_acon_item(void);

/* An INTEGER value's constant, when HIR built it from constants alone
 * (bounds are ADD/ADDI chains over ICONSTs): 1 and *out, else 0. */
static int f77_hconst(int v, int *out) {
    int a; int b;
    if (v < 0) return 0;
    if (h_kind[v] == HI_ICONST) { *out = h_val[v]; return 1; }
    if (h_kind[v] == HI_ADDI) {
        if (!f77_hconst(h_src1[v], &a)) return 0;
        *out = a + h_val[v];
        return 1;
    }
    if (h_kind[v] == HI_NEG) {
        if (!f77_hconst(h_src1[v], &a)) return 0;
        *out = -a;
        return 1;
    }
    if (h_kind[v] == HI_ADD || h_kind[v] == HI_SUB || h_kind[v] == HI_MUL) {
        if (!f77_hconst(h_src1[v], &a) || !f77_hconst(h_src2[v], &b)) return 0;
        *out = h_kind[v] == HI_ADD ? a + b : h_kind[v] == HI_SUB ? a - b : a * b;
        return 1;
    }
    return 0;
}

static void f77_acon_items(int items_off, int ctl_off) {
    int tail;
    tail = lx_stmt_len - ctl_off;        /* an item's own implied DO may move the text */
    f77_scan_from(items_off);
    for (;;) {
        f77_acon_item();
        if (lx_t != T_COMMA) break;
        if ((int)(lx_rts - lx_stmt) >= lx_stmt_len - tail - 1) break;
        f77_tok();
        if ((int)(lx_rts - lx_stmt) >= lx_stmt_len - tail) break;
    }
}

/* The end of the constructor value that starts at text offset b: the
 * ',' after it at its level, the '/' of '/)', or the ')' closing the
 * implied-DO it is in. */
static int f77_acon_item_end(int b) {
    int i; int d;
    d = 0;
    for (i = b; i < lx_stmt_len; i++) {
        int c;
        c = lx_stmt[i];
        if (c == '\'') { i = i + 1; while (i < lx_stmt_len && lx_stmt[i] != '\'') i = i + 1; continue; }
        if (c == '(') d = d + 1;
        else if (c == ')') { if (d == 0) return i; d = d - 1; }
        else if (d == 0 && (c == ',' || (c == '/' && i + 1 < lx_stmt_len && lx_stmt[i + 1] == ')'))) return i;
    }
    return i;
}

/* A constructor's value at the scanner that is an array expression:
 * F90 4.5 flattens it -- each of its elements in array element order,
 * handed to fn as f77_expr leaves a value -- and the scanner past it.
 * 1 when it was one (*cnt its elements, -1 if not constant), else 0. */
static int f77_aex_shape(int sy, int at, int *ext);
static int f77_expr_at(int from, int to);
static int f77_acon_flatten(void (*fn)(int v), int *cnt) {
    int b; int e; int sy; int at; int nt; int j; int c;
    int ext[F77_MAX_RANK]; int ci[F77_MAX_RANK];
    F77Loop lp[F77_MAX_RANK];
    F77AexSave asv;
    b = (int)(lx_rts - lx_stmt);
    e = f77_acon_item_end(b);
    sy = f77_aex_first(b, e, &at);
    if (sy < 0) return 0;
    *cnt = -1;
    nt = f77_aex_shape(sy, at, ext);
    if (nt <= 0) { f77_scan_from(e); return 1; }
    *cnt = 1;
    for (j = 0; j < nt; j++) *cnt = (*cnt >= 0 && f77_hconst(ext[j], &c)) ? *cnt * c : -1;
    for (j = nt - 1; j >= 0; j--)
        f77_loop_begin(&lp[j], f77_iconst(0), hi_emit(HI_ADDI, TY_INT, ext[j], -1, -1, NULL), f77_iconst(1));
    for (j = 0; j < nt; j++) ci[j] = hi_emit(HI_LOAD, TY_INT, lp[j].idx, -1, 0, NULL);
    f77_aex_enter(&asv, nt, ci, ext);
    fn(f77_expr_at(b, e));
    f77_aex_leave(&asv);
    for (j = 0; j < nt; j++) f77_loop_end(&lp[j]);
    f77_scan_from(e);
    return 1;
}

static void f77_acon_value(int v);
static void f77_acon_item(void) {
    int c;
    if (lx_t == T_LP && f77_implied_do(f77_acon_items)) { f77_acon_n = -1; return; }
    if (f77_acon_flatten(f77_acon_value, &c)) {
        f77_acon_n = (f77_acon_n >= 0 && c >= 0) ? f77_acon_n + c : -1;
        return;
    }
    if (f77_acon_n >= 0) f77_acon_n = f77_acon_n + 1;
    f77_acon_value(f77_expr());
}

/* The target element a constructor's value number p goes to. */
static int f77_acon_target(int p) {
    int cur[F77_MAX_RANK];
    int k;
    for (k = 0; k < f77_acon_rank; k++) cur[k] = f77_acon_idx[k];
    cur[f77_acon_tdim] = f77_sec_at(f77_acon_lo, f77_acon_st, p);
    return f77_elem_addr(f77_acon_s, cur, f77_acon_rank);
}

/* One value of a constructor assigned whole, as f77_expr left it: stored
 * to the target's next element, or assigned to it by an ELEMENTAL defined
 * assignment. */
static void f77_acon_value(int v) {
    int vty; int vhi;
    int p;
    int s;
    int de; int xo[F77_OPND_N];
    s = f77_acon_s;
    vty = ex_ty; vhi = ex_hi;
    if (f77_nerr > f77_acon_nerr) return;
    F77_OPND(xo, v);
    de = f77_aa_defined(s, 1, xo, 1);
    if (de == -2) return;
    if (de >= 0) {
        p = hi_emit(HI_LOAD, TY_INT, f77_acon_pos, -1, 0, NULL);
        f77_aa_defined_store(de, s, f77_acon_target(p), f77_acon_doff, f77_acon_dlen, xo);
        hi_emit(HI_STORE, TY_INT, f77_acon_pos, hi_emit(HI_ADDI, TY_INT, p, -1, 1, NULL), 0, NULL);
        return;
    }
    if (!f77_aa_value_ok(f77_sty[s] == TY_CHAR, vty)) return;
    if (!f77_aa_dt_ok(s, vty, ex_dt)) return;
    if (f77_acon_ty0 < 0) f77_acon_ty0 = vty;
    else if (vty != f77_acon_ty0) { f77_error("the values of an array constructor differ in type"); return; }
    if (vty == TY_CHAR) {
        /* F90 4.5: the same length too (gfortran checks the constant ones) */
        if (f77_acon_clen0 == -2) f77_acon_clen0 = ex_clen;
        else if (f77_acon_clen0 >= 0 && ex_clen >= 0 && ex_clen != f77_acon_clen0) {
            f77_error("the values of an array constructor differ in length");
            f77_acon_clen0 = -1;                 /* said once */
            return;
        }
        vhi = ex_len;
    }
    p = hi_emit(HI_LOAD, TY_INT, f77_acon_pos, -1, 0, NULL);
    f77_aa_store(s, f77_acon_target(p), f77_acon_doff, f77_acon_dlen, v, vty == TY_CHAR ? vhi : vty, vhi);
    hi_emit(HI_STORE, TY_INT, f77_acon_pos, hi_emit(HI_ADDI, TY_INT, p, -1, 1, NULL), 0, NULL);
}

static void f77_acon_assign(int s, int *idx, int *trip, int *lo, int *hi, int *st, int nt, int doff, int dlen) {
    int k;
    if (nt != 1) { f77_error("an array constructor is rank 1; the target is not"); return; }
    f77_acon_doff = doff;
    f77_acon_dlen = dlen;
    f77_acon_clen0 = -2;
    f77_acon_s = s;
    f77_acon_rank = f77_srank[s];
    for (k = 0; k < f77_acon_rank; k++) {
        f77_acon_idx[k] = idx[k];
        if (trip[k]) f77_acon_tdim = k;
    }
    k = f77_acon_tdim;
    f77_acon_lo = lo[k];
    f77_acon_st = st[k];
    f77_acon_ty0 = -1;
    f77_acon_nerr = f77_nerr;
    f77_acon_n = 0;
    f77_acon_pos = f77_int_temp();
    hi_emit(HI_STORE, TY_INT, f77_acon_pos, f77_iconst(0), 0, NULL);
    f77_tok();                                   /* ( */
    f77_tok();                                   /* / */
    for (;;) {
        f77_acon_item();
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
    if (lx_t != T_SLASH) { f77_error("expected /) after an array constructor"); return; }
    f77_tok();
    if (lx_t != T_RP) { f77_error("expected /) after an array constructor"); return; }
    f77_tok();
    /* both counts known: they must agree (gfortran's compile-time check) */
    {
        int e; int cl; int ch; int cs;
        if (f77_acon_n >= 0 && f77_hconst(lo[k], &cl) && f77_hconst(hi[k], &ch) && f77_hconst(st[k], &cs) && cs != 0)
            e = (ch - cl + cs) / cs;
        else
            e = f77_acon_n;
        if (e < 0) e = 0;
        if (f77_acon_n >= 0 && e != f77_acon_n) {
            char m[128];
            sprintf(m, "the array constructor has %d values for %d elements", f77_acon_n, e);
            f77_error(m);
            return;
        }
    }
}

/* Is a WHERE's mask in force for the assignment being compiled? */
static int f77_where_on(void) {
    return f77_where_tmp >= 0 && f77_where_depth == f77_inline_depth;
}

/* Is the shape ext[0..nt) the WHERE's mask's, as far as constants say? */
static int f77_where_conform(int *ext, int nt, char *msg) {
    int j;
    if (nt != f77_where_nt) { f77_error(msg); return 0; }
    for (j = 0; j < nt; j++) {
        int a; int b;
        if (f77_hconst(ext[j], &a) && f77_hconst(f77_where_ext[j], &b) && a != b) { f77_error(msg); return 0; }
    }
    return 1;
}

/* In an array assignment's loops (cnt the counts, first fastest): branch
 * past the element unless the mask holds for it (ELSEWHERE: unless it
 * does not), leaving the element's block current.  The block to go on
 * in, which the caller enters after the element. */
static int f77_where_guard(int *cnt, int *ext, int nt) {
    int off; int c; int j; int b_do; int b_skip;
    if (!f77_where_conform(ext, nt, "the shapes of a WHERE's mask and its assignment do not conform")) return -1;
    off = cnt[nt - 1];
    for (j = nt - 2; j >= 0; j--) {
        off = hi_emit(HI_MUL, TY_INT, off, f77_where_ext[j], 0, NULL);
        off = hi_emit(HI_ADD, TY_INT, off, cnt[j], 0, NULL);
    }
    off = hi_emit(HI_MUL, TY_INT, off, f77_iconst(4), 0, NULL);
    c = hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADD, HL_ADDR_TY, f77_where_tmp, off, 0, NULL), -1, 0, NULL);
    c = hi_emit(HI_SEQ, TY_INT, c, f77_iconst(f77_where_want), 0, NULL);
    b_do = hir_new_block();
    b_skip = hir_new_block();
    hi_emit(HI_BRC, TY_VOID, c, b_do, b_skip, NULL);
    f77_cur_blk_live = 0;
    f77_begin_blk(b_do);
    return b_skip;
}

/* An array assignment (Fortran 90): A(section) = e, or A = e for the whole
 * array (whole; lx_t past the name, else past the section's '(').
 * - e a scalar: it and the scalar subscripts are evaluated once, before
 *   the loops, and stored to every element.
 * - e an array expression: loops over the left side's shape, the first
 *   triplet innermost, and e parsed once inside them, its array operands
 *   the elements the loops' counts reach (f77_aex_elem).  F90 evaluates e
 *   whole before any element is stored, so when the left side's array is
 *   named in e -- A(I:J,K) = A(I,K)*C(1:N), whose first store changes
 *   A(I,K) -- the values go to a temporary first and are copied after. */
static int f77_hoist(int from, int *to);
static int f77_av_find(int from, int to, int *b, int *close);
/* Does the text [from, to) hold an array-valued reference or constructor? */
static int f77_av_inside(int from, int to) {
    int b; int c;
    return f77_av_find(from, to, &b, &c) != 0;
}
/* X = ... with X an ALLOCATABLE array: it shall be allocated (Fortran 95
 * 6.3.1.2, an unallocated array is not defined or referenced).  Fortran
 * 2003 allocates it there instead, and programs written since lean on
 * that; taken without a word, the assignment stored nothing -- X has no
 * elements -- and the next statement to read X read from address 0, which
 * on this machine is crt0 (gfortran's realloc_on_assign_15.f90: it
 * "agreed", printing nothing, and the interpreter's memcheck counted 4,000
 * loads through a null pointer).  Said at run time, by name. */
static void f77_need_allocated(int s) {
    int args[3];
    int n;
    n = (int)strlen(f77_sname[s]);
    args[0] = f77_desc_base(s);
    args[1] = hi_emit(HI_SADDR, HL_ADDR_TY, -1, -1, f77_intern_str(f77_sname[s], n), NULL);
    args[2] = f77_iconst(n);
    f77_call_i("f77_need_allocated", 3, args);
}

static void f77_array_assign1(int s, int whole);
static void f77_array_assign(int s, int whole) {
    int mk;
    mk = f77_tfree_mark();
    f77_array_assign1(s, whole);
    f77_tfree_to(mk);
}

static void f77_array_assign1(int s, int whole) {
    int idx[F77_MAX_RANK]; int trip[F77_MAX_RANK];
    int lo[F77_MAX_RANK]; int hi[F77_MAX_RANK]; int st[F77_MAX_RANK];
    int ext[F77_MAX_RANK]; int tdim[F77_MAX_RANK];
    F77Loop lp[F77_MAX_RANK];
    int v; int vty; int vhi; int vlen;
    int k;
    int overlap;  /* the value may change as it is stored (f77_asg_overlap) */
    int nt;
    int rank;
    int ty;
    int mty;
    int isch;     /* a CHARACTER array: elements are addresses, stored by f77_char_assign */
    int dlen;     /* its elements' length (the target substring's, if any) */
    int doff;     /* the target substring's offset in each element, or -1 */
    int de;       /* an ELEMENTAL defined assignment's specific, or -1 */
    int xo[F77_OPND_N];
    rank = f77_srank[s];
    ty = f77_sty[s];
    if (ty == TY_DERIVED && f77_dt_nalloc(f77_sdt[s]) != 0) {
        f77_error("an array assignment of structures with ALLOCATABLE components is not supported");
        lx_t = T_EOF;
        return;
    }
    mty = f77_mty(s);
    isch = ty == TY_CHAR;
    dlen = -1;
    doff = -1;
    for (k = 0; k < F77_MAX_RANK; k++) idx[k] = -1;
    if (whole) {
        if (f77_salloc[s] && !f77_sptr[s] && !f77_sarg[s]) f77_need_allocated(s);
        for (k = 0; k < rank; k++) {
            trip[k] = 1;
            f77_dim_bounds(s, k, &lo[k], &hi[k]);
            if (hi[k] < 0) { f77_error("an assumed-size array cannot be assigned whole"); return; }
            st[k] = f77_iconst(1);
        }
        nt = rank;
    } else {
        nt = f77_section_subs(s, idx, trip, lo, hi, st);
        if (nt < 0) return;
    }
    if (isch) {
        int clen;
        dlen = f77_char_lenv(s, &clen);
        if (lx_t == T_LP) {                     /* C(:)(2:3) = ... */
            doff = f77_substr_off(dlen, clen);
            if (doff < 0) return;
            dlen = ex_len;
        }
    }
    if (lx_t != T_ASSIGN) { f77_error("expected ="); return; }
    f77_tok();
    f77_sstored[s] = 1;
    overlap = f77_asg_overlap((int)(lx_rts - lx_stmt), s);
    if (lx_t == T_LP && lx_rp < lx_rpe && *lx_rp == '/' && f77_match_paren((int)(lx_rts - lx_stmt)) >= lx_stmt_len &&
        !f77_av_inside((int)(lx_rts - lx_stmt) + 2, lx_stmt_len - 2) && !f77_where_on() && !overlap) {
        /* a constructor as the whole right side, stored as its values are
         * parsed -- unless it holds a constructor or an array-valued
         * reference, which the hoist below evaluates first, as it does
         * every constructor under a WHERE (the mask picks among the
         * elements, not among the values) and one whose values storing
         * them could change (X = (/ X(2), X(1) /)) */
        f77_acon_assign(s, idx, trip, lo, hi, st, nt, doff, dlen);
        return;
    }
    {
        /* array-valued intrinsics and constructors in the right side:
         * evaluated whole, first (f77_hoist) */
        int rhs; int end; int nerr0;
        rhs = (int)(lx_rts - lx_stmt);
        end = lx_stmt_len;
        nerr0 = f77_nerr;
        if (f77_hoist(rhs, &end)) f77_scan_from(rhs);
        if (f77_nerr > nerr0) { lx_t = T_EOF; return; }
    }
    /* under a WHERE a scalar too goes through the loops below, which
     * test the mask */
    if (!f77_text_has_array_expr((int)(lx_rts - lx_stmt)) && !f77_where_on()) {
        /* a scalar to every element */
        int snap;
        v = f77_expr();
        vty = ex_ty; vhi = ex_hi; vlen = ex_len;
        F77_OPND(xo, v);
        snap = -1;
        if (overlap && (vty == TY_CHAR || vty == TY_DERIVED || vty == TY_DCPLX)) {
            /* a value that is storage, the target's own it may be: read
             * before any element is stored (C(1:3)(2:4) = C(1)(1:3)) */
            snap = f77_tmp_bytes(f77_opnd_size(xo));
            f77_opnd_put(snap, xo, -1);
            f77_opnd_take(snap, xo);
            v = xo[0];
        }
        de = f77_aa_defined(s, nt, xo, 0);
        if (de == -2 || (de < 0 && (!f77_aa_value_ok(isch, vty) || !f77_aa_dt_ok(s, vty, ex_dt)))) return;
        if (de < 0 && !isch && ty != TY_DERIVED) v = f77_cvt(v, &vhi, vty, ty);
        for (k = rank - 1; k >= 0; k--)
            if (trip[k]) f77_loop_begin(&lp[k], lo[k], hi[k], st[k]);
        {
            int cur[F77_MAX_RANK];
            for (k = 0; k < rank; k++)
                cur[k] = trip[k] ? f77_sec_loopv(lo[k], hi_emit(HI_LOAD, TY_INT, lp[k].idx, -1, 0, NULL)) : idx[k];
            if (de >= 0) f77_aa_defined_store(de, s, f77_elem_addr(s, cur, rank), doff, dlen, xo);
            else f77_aa_store(s, f77_elem_addr(s, cur, rank), doff, dlen, v, isch ? vlen : ty, vhi);
        }
        for (k = 0; k < rank; k++)
            if (trip[k]) f77_loop_end(&lp[k]);
        if (snap >= 0) f77_tmp_free(snap);
        return;
    }
    /* an array expression */
    {
        int j;
        int tslot;    /* the temporary's address (f77_aa_tmp) */
        int lslot;    /* a CHARACTER value's length, for a defined assignment */
        int nel;      /* the temporary's elements */
        int esz;      /* a target element's bytes: an HIR value */
        F77AexSave asv;
        int nerr0;
        int b_wskip;
        F77Loop cl[F77_MAX_RANK];
        int cnt[F77_MAX_RANK];
        if (nt > 8) { f77_error("too many dimensions in an array expression"); return; }
        j = 0;
        for (k = 0; k < rank; k++) {
            if (!trip[k]) continue;
            ext[j] = f77_extent(lo[k], hi[k], st[k]);
            tdim[j] = k;
            j = j + 1;
        }
        esz = isch ? dlen : f77_iconst(f77_esize(s));
        tslot = -1; lslot = -1; nel = -1;
        if (overlap) {
            nel = ext[0];
            for (j = 1; j < nt; j++) nel = hi_emit(HI_MUL, TY_INT, nel, ext[j], 0, NULL);
            tslot = f77_int_temp();
            hi_emit(HI_STORE, HL_ADDR_TY, tslot, f77_iconst(0), 0, NULL);
            lslot = f77_int_temp();
        }
        for (j = nt - 1; j >= 0; j--)
            f77_loop_begin(&cl[j], f77_iconst(0), hi_emit(HI_ADDI, TY_INT, ext[j], -1, -1, NULL), f77_iconst(1));
        for (j = 0; j < nt; j++) cnt[j] = hi_emit(HI_LOAD, TY_INT, cl[j].idx, -1, 0, NULL);
        b_wskip = f77_where_on() ? f77_where_guard(cnt, ext, nt) : -1;
        nerr0 = f77_nerr;
        f77_aex_enter(&asv, nt, cnt, ext);
        v = f77_expr();
        vty = ex_ty; vhi = ex_hi; vlen = ex_len;
        F77_OPND(xo, v);
        f77_aex_leave(&asv);
        if (f77_nerr > nerr0) return;
        de = f77_aa_defined(s, nt, xo, nt);
        if (de == -2 || (de < 0 && (!f77_aa_value_ok(isch, vty) || !f77_aa_dt_ok(s, vty, ex_dt)))) return;
        if (overlap) {
            /* the temporary, in the loops' order: count[0] fastest; its
             * elements the target's, or the values themselves when a
             * defined assignment's procedure is to have them */
            int at; int vsz;
            vsz = de >= 0 ? f77_opnd_size(xo) : esz;
            at = f77_aa_tmp(tslot, nel, vsz);
            at = hi_emit(HI_ADD, HL_ADDR_TY, at, f77_aa_tmp_off(cnt, ext, nt, vsz), 0, NULL);
            if (de >= 0) f77_opnd_put(at, xo, lslot);
            else if (isch) f77_char_assign(at, dlen, v, vlen);
            else if (ty == TY_DERIVED) f77_copy_n(at, f77_dcx_arg(v), esz);
            else f77_store_at(at, mty, v, vty, vhi);
        } else if (de >= 0) {
            f77_aa_defined_store(de, s, f77_aa_target(s, idx, tdim, lo, st, cnt, nt), doff, dlen, xo);
        } else {
            f77_aa_store(s, f77_aa_target(s, idx, tdim, lo, st, cnt, nt), doff, dlen, v, isch ? vlen : vty, vhi);
        }
        if (b_wskip >= 0) { f77_goto_blk(b_wskip); f77_begin_blk(b_wskip); }
        for (j = 0; j < nt; j++) f77_loop_end(&cl[j]);
        if (overlap) {
            /* then the copy, in the same order, and the temporary freed */
            for (j = nt - 1; j >= 0; j--)
                f77_loop_begin(&cl[j], f77_iconst(0), hi_emit(HI_ADDI, TY_INT, ext[j], -1, -1, NULL), f77_iconst(1));
            {
                int at; int vsz;
                for (j = 0; j < nt; j++) cnt[j] = hi_emit(HI_LOAD, TY_INT, cl[j].idx, -1, 0, NULL);
                b_wskip = f77_where_on() ? f77_where_guard(cnt, ext, nt) : -1;
                if (de >= 0 && xo[1] == TY_CHAR) xo[3] = hi_emit(HI_LOAD, TY_INT, lslot, -1, 0, NULL);
                vsz = de >= 0 ? f77_opnd_size(xo) : esz;
                at = hi_emit(HI_LOAD, HL_ADDR_TY, tslot, -1, 0, NULL);
                at = hi_emit(HI_ADD, HL_ADDR_TY, at, f77_aa_tmp_off(cnt, ext, nt, vsz), 0, NULL);
                if (de >= 0) {
                    f77_opnd_take(at, xo);
                } else if (isch) {
                    v = at;
                    vty = dlen;
                } else if (ty == TY_DERIVED) {
                    v = at;
                } else {
                    v = f77_load_at(at, mty);
                    vty = mty == TY_SHORT || mty == F77_TY_BYTE ? TY_INT : ty;
                }
                vhi = ex_hi;
                if (de >= 0) f77_aa_defined_store(de, s, f77_aa_target(s, idx, tdim, lo, st, cnt, nt), doff, dlen, xo);
                else f77_aa_store(s, f77_aa_target(s, idx, tdim, lo, st, cnt, nt), doff, dlen, v, vty, vhi);
                if (b_wskip >= 0) { f77_goto_blk(b_wskip); f77_begin_blk(b_wskip); }
            }
            for (j = 0; j < nt; j++) f77_loop_end(&cl[j]);
            f77_tmp_free(hi_emit(HI_LOAD, HL_ADDR_TY, tslot, -1, 0, NULL));
        }
    }
}

/* An intrinsic reference's arguments, read from the text: lx_t is the
 * first token after its '('.  Each argument's text [from, to) -- to at the
 * ',' or ')' after it -- and its keyword ("" when positional); end is past
 * the ')'.  Text-level, so that each argument can be parsed where the
 * caller wants it: a reduction's ARRAY and MASK inside its loops. */
#define F77_MAX_IARGS F77_MAX_ACTUALS   /* a call's actuals too (f77_hoist_actuals) */
typedef struct {
    int n;
    int from[F77_MAX_IARGS];
    int to[F77_MAX_IARGS];
    char kw[F77_MAX_IARGS][16];
    int end;
} F77Args;

/* The arguments of the reference whose '(' is at text offset open. */
static int f77_args_at(int open, F77Args *a) {
    int a0;
    int i;
    int b;
    int depth;
    a0 = open + 1;
    a->end = f77_match_paren(open);
    a->n = 0;
    depth = 0;
    b = a0;
    for (i = a0; i < a->end; i++) {
        int c;
        c = lx_stmt[i];
        if (c == '\'') { i = i + 1; while (i < a->end && lx_stmt[i] != '\'') i = i + 1; continue; }
        if (c == '(') { depth = depth + 1; continue; }
        if (c == ')' && depth > 0) { depth = depth - 1; continue; }
        if ((c == ',' && depth == 0) || (c == ')' && depth == 0)) {
            int j;
            int k;
            if (a->n >= F77_MAX_IARGS) { f77_error("more arguments than f77 takes in one reference (F77_MAX_ACTUALS)"); return 0; }
            k = a->n;
            a->kw[k][0] = 0;
            /* KEYWORD=, not == */
            j = b;
            while (j < i && (lx_isalpha(lx_stmt[j]) || lx_stmt[j] == '_')) j = j + 1;
            if (j > b && j < i && lx_stmt[j] == '=' && lx_stmt[j + 1] != '=' && j - b < 16) {
                memcpy(a->kw[k], lx_stmt + b, (size_t)(j - b));
                a->kw[k][j - b] = 0;
                b = j + 1;
            }
            a->from[k] = b;
            a->to[k] = i;
            a->n = k + 1;
            b = i + 1;
            if (c == ')') break;
        }
    }
    if (a->n == 1 && a->from[0] == a->to[0]) a->n = 0;     /* F() */
    return 1;
}

static int f77_intr_args(F77Args *a) { return f77_args_at((int)(lx_rts - lx_stmt) - 1, a); }

/* Parse the expression that is the text [from, to): its value, ex_ty and
 * ex_hi as f77_expr leaves them.  It must use all of the text. */
static int f77_expr_at(int from, int to) {
    int v; int nerr0; int ty; int hi; int lg;
    nerr0 = f77_nerr;
    f77_scan_from(from);
    v = f77_expr();
    ty = ex_ty; hi = ex_hi; lg = ex_log;
    if ((int)(lx_rts - lx_stmt) != to && !(lx_t == T_EOF && to == lx_stmt_len) && f77_nerr == nerr0)
        f77_error("unexpected text in an intrinsic's argument");
    ex_ty = ty; ex_hi = hi; ex_log = lg;
    return v;
}

/* MAX((hi - lo + st)/st, 0): the number of elements a triplet reaches. */
static int f77_extent(int lo, int hi, int st) {
    int e;
    int cl; int ch; int cs;
    if (lo >= 0 && f77_vec_find(lo) >= 0) return hi;     /* a vector subscript's: the vector's */
    /* constant bounds, a constant extent: what the conformance check reads */
    if (f77_hconst(lo, &cl) && f77_hconst(hi, &ch) && f77_hconst(st, &cs) && cs != 0) {
        e = (ch - cl + cs) / cs;
        return f77_iconst(e > 0 ? e : 0);
    }
    e = hi_emit(HI_SUB, TY_INT, hi, lo, 0, NULL);
    e = hi_emit(HI_ADD, TY_INT, e, st, 0, NULL);
    e = hi_emit(HI_DIV, TY_INT, e, st, 0, NULL);
    return f77_select(hi_emit(HI_SGT, TY_INT, e, f77_iconst(0), 0, NULL), e, f77_iconst(0));
}

/* The shape of the operand f77_aex_first found (array sy, its name at
 * text offset at): its rank, ext[] the extents.  A section's bounds are
 * evaluated here, before the loops (and again for each element: loop-
 * invariant).  -1 on error. */
static int f77_aex_shape(int sy, int at, int *ext) {
    int idx[F77_MAX_RANK]; int trip[F77_MAX_RANK];
    int lo[F77_MAX_RANK]; int hi[F77_MAX_RANK]; int st[F77_MAX_RANK];
    int k;
    int nt;
    f77_scan_from(at);
    f77_tok();                                       /* the name */
    if (lx_t == T_LP) {
        f77_tok();
        nt = f77_section_subs(sy, idx, trip, lo, hi, st);
        if (nt < 0) return -1;
        nt = 0;
        for (k = 0; k < f77_srank[sy]; k++)
            if (trip[k]) { ext[nt] = f77_extent(lo[k], hi[k], st[k]); nt = nt + 1; }
        return nt;
    }
    for (k = 0; k < f77_srank[sy]; k++) {
        f77_dim_bounds(sy, k, &lo[k], &hi[k]);
        if (hi[k] < 0) { f77_error("an assumed-size array has no shape to reduce over"); return -1; }
        ext[k] = f77_extent(lo[k], hi[k], f77_iconst(1));
    }
    return f77_srank[sy];
}

/* A reduction's accumulation (Fortran 90), apart from where its elements
 * come from -- an array expression parsed in loops (f77_reduce), or a
 * hidden array along one dimension (f77_av_reddim):
 * f77_red_begin, then per element f77_red_count (its ordinal, from 1)
 * and, when the mask holds for it, f77_red_take; then f77_red_end.
 *
 * SUM and PRODUCT: the first element taken is the accumulator, the next
 * ones added (multiplied) to it -- the type is the element's, known only
 * once it is parsed -- and 0 (1) of that type when none is.
 * MAXVAL MINVAL MAXLOC MINLOC: libgfortran's order, so that NaNs go as
 * gfortran has them: the location is that of the first element taken
 * (with MASK, the first for which it holds), the first element that is
 * not a NaN sets the extreme, and only a strictly greater (less) one moves
 * it; MAXVAL of no elements is -HUGE-1 for INTEGER, -HUGE for REAL
 * (MINVAL +HUGE), of NaNs alone a NaN.
 * COUNT ANY ALL, and DOT_PRODUCT of LOGICAL arrays (ANY of the .AND.s). */
typedef struct {
    int in;
    char *fname;
    int acc; int found; int pos; int loc;
    int ty; int rlog;
} F77Red;

static void f77_red_begin(F77Red *R, int in, char *fname) {
    R->in = in;
    R->fname = fname;
    R->acc = f77_char_temp(16);
    R->found = f77_int_temp(); R->pos = f77_int_temp(); R->loc = f77_int_temp();
    hi_emit(HI_STORE, TY_INT, R->found, f77_iconst(0), 0, NULL);
    hi_emit(HI_STORE, TY_INT, R->pos, f77_iconst(0), 0, NULL);
    hi_emit(HI_STORE, TY_INT, R->loc, f77_iconst(0), 0, NULL);
    /* DOT_PRODUCT too: of LOGICAL arrays it is ANY of the .AND.s, which
     * began from whatever the temporary held (a numeric one sets its own
     * first element) */
    if (in == IN_COUNT || in == IN_ANY || in == IN_ALL || in == IN_DOTP)
        hi_emit(HI_STORE, TY_INT, R->acc, f77_iconst(in == IN_ALL ? 1 : 0), 0, NULL);
    R->ty = -1;
    R->rlog = 0;
}

/* The next element's ordinal, from 1, counted. */
static int f77_red_count(F77Red *R) {
    int p;
    p = hi_emit(HI_LOAD, TY_INT, R->pos, -1, 0, NULL);
    p = hi_emit(HI_ADDI, TY_INT, p, -1, 1, NULL);
    hi_emit(HI_STORE, TY_INT, R->pos, p, 0, NULL);
    return p;
}

/* Element x (xty, xhi, xlog) taken, its ordinal p.  It may branch: the
 * caller goes on to its next element from the block left current, and
 * b_next is where an element not taken goes. */
static void f77_red_take(F77Red *R, int x, int xty, int xhi, int xlog, int p, int b_next) {
    int in; int ismax; int isminmax; int ty;
    static char m[160];
    in = R->in;
    ismax = in == IN_MAXLOC || in == IN_MAXVAL;
    isminmax = in >= IN_MAXLOC && in <= IN_MINVAL;
    if (xty == TY_CHAR) { sprintf(m, "%s of a CHARACTER array", R->fname); f77_error(m); xty = TY_INT; }
    ty = xty;
    R->ty = ty;
    R->rlog = xlog;
    if (in == IN_COUNT || in == IN_ANY || in == IN_ALL || (in == IN_DOTP && xlog)) {
        int a0;
        if (!xlog) { sprintf(m, "%s needs a LOGICAL array", R->fname); f77_error(m); }
        a0 = hi_emit(HI_LOAD, TY_INT, R->acc, -1, 0, NULL);
        if (in == IN_COUNT) a0 = hi_emit(HI_ADD, TY_INT, a0, hi_emit(HI_SNE, TY_INT, x, f77_iconst(0), 0, NULL), 0, NULL);
        else if (in == IN_ALL) a0 = hi_emit(HI_AND, TY_INT, a0, x, 0, NULL);
        else a0 = hi_emit(HI_OR, TY_INT, a0, x, 0, NULL);
        hi_emit(HI_STORE, TY_INT, R->acc, a0, 0, NULL);
        return;
    }
    if (!isminmax) {
        /* SUM, PRODUCT, numeric DOT_PRODUCT */
        int b_first; int b_more; int fb;
        if (xlog) { sprintf(m, "%s of a LOGICAL array", R->fname); f77_error(m); }
        b_first = hir_new_block(); b_more = hir_new_block();
        fb = hi_emit(HI_LOAD, TY_INT, R->found, -1, 0, NULL);
        hi_emit(HI_BRC, TY_VOID, fb, b_more, b_first, NULL);
        f77_cur_blk_live = 0;
        f77_begin_blk(b_first);
        f77_store_at(R->acc, ty, x, ty, xhi);
        hi_emit(HI_STORE, TY_INT, R->found, f77_iconst(1), 0, NULL);
        f77_goto_blk(b_next);
        f77_begin_blk(b_more);
        {
            int a0; int a0hi;
            a0 = f77_load_at(R->acc, ty);
            a0hi = ex_hi;
            a0 = f77_binop(in == IN_PRODUCT ? T_STAR : T_PLUS, a0, ty, a0hi, x, ty, xhi);
            f77_store_at(R->acc, ty, a0, ty, ex_hi);
        }
        return;
    }
    {
        int fb; int b_first; int b_more; int b_take; int c;
        if (xlog || (ty != TY_INT && ty != TY_FLOAT && ty != TY_DOUBLE)) {
            sprintf(m, "%s needs an INTEGER, REAL or DOUBLE PRECISION array", R->fname);
            f77_error(m);
            ty = TY_INT;
            R->ty = ty;
        }
        /* the location is the first element's taken, for a non-empty array */
        {
            int b_one; int b_go; int l0;
            b_one = hir_new_block(); b_go = hir_new_block();
            l0 = hi_emit(HI_LOAD, TY_INT, R->loc, -1, 0, NULL);
            hi_emit(HI_BRC, TY_VOID, hi_emit(HI_SEQ, TY_INT, l0, f77_iconst(0), 0, NULL), b_one, b_go, NULL);
            f77_cur_blk_live = 0;
            f77_begin_blk(b_one);
            hi_emit(HI_STORE, TY_INT, R->loc, p, 0, NULL);
            f77_goto_blk(b_go);
            f77_begin_blk(b_go);
        }
        b_first = hir_new_block(); b_more = hir_new_block(); b_take = hir_new_block();
        fb = hi_emit(HI_LOAD, TY_INT, R->found, -1, 0, NULL);
        hi_emit(HI_BRC, TY_VOID, fb, b_more, b_first, NULL);
        f77_cur_blk_live = 0;
        /* not found yet: take x unless it is a NaN */
        f77_begin_blk(b_first);
        if (ty == TY_DOUBLE) c = f77_fp64_call2("__fp64_eq", x, xhi, x, xhi, NULL);
        else if (ty == TY_FLOAT) c = hi_emit(HI_FEQ, TY_INT, x, x, 0, NULL);
        else c = f77_iconst(1);
        hi_emit(HI_BRC, TY_VOID, c, b_take, b_next, NULL);
        f77_cur_blk_live = 0;
        /* found: take x only past the extreme */
        f77_begin_blk(b_more);
        {
            int mx; int mh;
            mx = f77_load_at(R->acc, ty);
            mh = ex_hi;
            if (ty == TY_DOUBLE)
                c = ismax ? f77_fp64_call2("__fp64_lt", mx, mh, x, xhi, NULL) : f77_fp64_call2("__fp64_lt", x, xhi, mx, mh, NULL);
            else if (ty == TY_FLOAT)
                c = ismax ? hi_emit(HI_FLT, TY_INT, mx, x, 0, NULL) : hi_emit(HI_FLT, TY_INT, x, mx, 0, NULL);
            else
                c = ismax ? hi_emit(HI_SLT, TY_INT, mx, x, 0, NULL) : hi_emit(HI_SLT, TY_INT, x, mx, 0, NULL);
        }
        hi_emit(HI_BRC, TY_VOID, c, b_take, b_next, NULL);
        f77_cur_blk_live = 0;
        f77_begin_blk(b_take);
        f77_store_at(R->acc, ty, x, ty, xhi);
        hi_emit(HI_STORE, TY_INT, R->loc, p, 0, NULL);
        hi_emit(HI_STORE, TY_INT, R->found, f77_iconst(1), 0, NULL);
    }
}

/* The reduction's value, after its elements: ex_ty, ex_hi, ex_log set.
 * MAXLOC and MINLOC give the location, an ordinal from 1 (0: none). */
static int f77_red_end(F77Red *R) {
    int in; int ismax; int ty;
    in = R->in;
    ismax = in == IN_MAXLOC || in == IN_MAXVAL;
    ty = R->ty < 0 ? TY_INT : R->ty;
    ex_log = 0;
    if (in == IN_COUNT || in == IN_ANY || in == IN_ALL || (in == IN_DOTP && R->rlog)) {
        ex_ty = TY_INT; ex_hi = -1; ex_log = in != IN_COUNT;
        return hi_emit(HI_LOAD, TY_INT, R->acc, -1, 0, NULL);
    }
    if (in == IN_MAXLOC || in == IN_MINLOC) {
        ex_ty = TY_INT; ex_hi = -1;
        return hi_emit(HI_LOAD, TY_INT, R->loc, -1, 0, NULL);
    }
    if (!(in >= IN_MAXLOC && in <= IN_MINVAL)) {
        /* none taken: 0 (1) of the type */
        int b_none; int b_done; int fb; int z; int zhi;
        b_none = hir_new_block(); b_done = hir_new_block();
        fb = hi_emit(HI_LOAD, TY_INT, R->found, -1, 0, NULL);
        hi_emit(HI_BRC, TY_VOID, fb, b_done, b_none, NULL);
        f77_cur_blk_live = 0;
        f77_begin_blk(b_none);
        zhi = -1;
        z = f77_cvt(f77_iconst(in == IN_PRODUCT ? 1 : 0), &zhi, TY_INT, ty);
        f77_store_at(R->acc, ty, z, ty, zhi);
        f77_goto_blk(b_done);
        f77_begin_blk(b_done);
        return f77_load_at(R->acc, ty);
    }
    /* MAXVAL/MINVAL: nothing found -- no element taken (none, or none
     * the mask holds for) has no location: -HUGE (+HUGE); else they were
     * all NaNs: a NaN */
    {
        int b_none; int b_done; int fb; int p; int e;
        b_none = hir_new_block(); b_done = hir_new_block();
        fb = hi_emit(HI_LOAD, TY_INT, R->found, -1, 0, NULL);
        hi_emit(HI_BRC, TY_VOID, fb, b_done, b_none, NULL);
        f77_cur_blk_live = 0;
        f77_begin_blk(b_none);
        p = hi_emit(HI_LOAD, TY_INT, R->loc, -1, 0, NULL);
        e = hi_emit(HI_SEQ, TY_INT, p, f77_iconst(0), 0, NULL);
        if (ty == TY_INT) {
            /* F90 13.13.63: "the negative number of the largest magnitude",
             * -HUGE-1 in two's complement (gfortran's); -HUGE was wrong */
            hi_emit(HI_STORE, TY_INT, R->acc, f77_iconst(ismax ? (int)(-2147483647 - 1) : 2147483647), 0, NULL);
        } else if (ty == TY_FLOAT) {
            int big; int nan;
            union { float f; int i; } u;
            u.f = ismax ? -3.4028234663852886e38f : 3.4028234663852886e38f;
            big = f77_iconst(u.i);
            nan = f77_iconst(0x7FC00000);
            hi_emit(HI_STORE, TY_INT, R->acc, f77_select(e, big, nan), 0, NULL);
        } else {
            int hlo; int hhi; int nlo; int nhi; int a4;
            hlo = f77_dconst(ismax ? -1.7976931348623157e308 : 1.7976931348623157e308, &hhi);
            nlo = f77_iconst(0);
            nhi = f77_iconst(0x7FF80000);
            hi_emit(HI_STORE, TY_INT, R->acc, f77_select(e, hlo, nlo), 0, NULL);
            a4 = hi_emit(HI_ADDI, HL_ADDR_TY, R->acc, -1, 4, NULL);
            hi_emit(HI_STORE, TY_INT, a4, f77_select(e, hhi, nhi), 0, NULL);
        }
        f77_goto_blk(b_done);
        f77_begin_blk(b_done);
    }
    return f77_load_at(R->acc, ty);
}

/* Fortran 90's reductions of an array expression (lx_t just past the '('):
 * SUM PRODUCT MAXVAL MINVAL ([ARRAY=]e [,MASK=m]), COUNT ANY ALL (mask),
 * MAXLOC MINLOC (e, [DIM=]1 [,MASK=m]), DOT_PRODUCT (a, b).  Loops over the
 * shape of e's first operand (f77_aex_first), first dimension fastest,
 * with m and e parsed inside them as an array assignment's right side is
 * (f77_aex_k).  DIM= is 1 on a rank-1 argument; DIM elsewhere gives an
 * array, refused.  A second positional argument holding an array operand
 * is MASK (F2003 allows that form, and gfortran takes it), else DIM.
 *
 * SUM and PRODUCT: the first element taken is the accumulator, the next
 * ones added (multiplied) to it -- the type is the element expression's,
 * known only once it is parsed -- and 0 (1) of that type when none is.
 * MAXVAL MINVAL MAXLOC MINLOC: libgfortran's order, so that NaNs go as
 * gfortran has them: the location is that of the first element taken
 * (with MASK, the first for which it holds), the first element that is
 * not a NaN sets the extreme, and only a strictly greater (less) one moves
 * it; MAXVAL of no elements is -HUGE (MINVAL +HUGE), of NaNs alone a NaN.
 * DOT_PRODUCT: SUM(CONJG(a)*b) (numeric), ANY(a .AND. b) (LOGICAL).  A
 * loop with branches in the front end, no new HIR. */
static int f77_reduce1(int in);
static int f77_reduce(int in) {
    int mk; int r; int a0; int end; int rty; int rhi; int rlog;
    mk = f77_tfree_mark();
    a0 = (int)(lx_rts - lx_stmt);
    end = f77_match_paren(a0 - 1) - 1;
    if (f77_hoist(a0, &end)) f77_scan_from(a0);
    r = f77_reduce1(in);
    rty = ex_ty; rhi = ex_hi; rlog = ex_log;
    f77_tfree_to(mk);
    ex_ty = rty; ex_hi = rhi; ex_log = rlog;
    return r;
}

static int f77_reduce1(int in) {
    F77Args A;
    int arr; int arr2; int mask; int dim;
    int sy; int at;
    int ext[F77_MAX_RANK]; int ext2[F77_MAX_RANK];
    int nt;
    int k;
    int wantloc; int islog;
    F77Red R;
    F77AexSave asv;
    F77Loop lp[F77_MAX_RANK];
    char *fname;
    static char m[160];
    wantloc = in == IN_MAXLOC || in == IN_MINLOC;
    islog = in == IN_COUNT || in == IN_ANY || in == IN_ALL;
    fname = in == IN_MAXLOC ? "MAXLOC" : in == IN_MINLOC ? "MINLOC" : in == IN_MAXVAL ? "MAXVAL" :
            in == IN_MINVAL ? "MINVAL" : in == IN_SUM ? "SUM" : in == IN_PRODUCT ? "PRODUCT" :
            in == IN_COUNT ? "COUNT" : in == IN_ANY ? "ANY" : in == IN_ALL ? "ALL" : "DOT_PRODUCT";
    ex_ty = TY_INT; ex_hi = -1; ex_log = 0;
    if (!f77_intr_args(&A)) return f77_iconst(0);
    arr = -1; arr2 = -1; mask = -1; dim = -1;
    for (k = 0; k < A.n; k++) {
        char *kw;
        kw = A.kw[k];
        if (in == IN_DOTP) {
            if ((kw[0] == 0 && k == 0) || strcmp(kw, "VECTOR_A") == 0) { if (arr >= 0) goto badarg; arr = k; }
            else if ((kw[0] == 0 && k == 1) || strcmp(kw, "VECTOR_B") == 0) { if (arr2 >= 0) goto badarg; arr2 = k; }
            else goto badarg;
            continue;
        }
        if ((kw[0] == 0 && k == 0) || strcmp(kw, islog ? "MASK" : "ARRAY") == 0) {
            if (arr >= 0) goto badarg;
            arr = k;
        } else if (strcmp(kw, "DIM") == 0) {
            if (dim >= 0) goto badarg;
            dim = k;
        } else if (!islog && strcmp(kw, "MASK") == 0) {
            if (mask >= 0) goto badarg;
            mask = k;
        } else if (kw[0] == 0 && k == 1) {
            if (!islog && f77_aex_first(A.from[k], A.to[k], &at) >= 0) mask = k;
            else dim = k;
        } else if (kw[0] == 0 && k == 2 && !islog) {
            if (mask >= 0) goto badarg;
            mask = k;
        } else goto badarg;
    }
    if (arr < 0 || (in == IN_DOTP && arr2 < 0)) goto badarg;
    sy = f77_aex_first(A.from[arr], A.to[arr], &at);
    if (sy < 0) { sprintf(m, "%s needs an array", fname); f77_error(m); return f77_iconst(0); }
    nt = f77_aex_shape(sy, at, ext);
    if (nt <= 0) return f77_iconst(0);
    if (nt > 8) { f77_error("too many dimensions in an array expression"); return f77_iconst(0); }
    if (in == IN_DOTP) {
        int sy2;
        sy2 = f77_aex_first(A.from[arr2], A.to[arr2], &at);
        if (sy2 < 0) { f77_error("DOT_PRODUCT needs two arrays"); return f77_iconst(0); }
        if (nt != 1 || f77_aex_shape(sy2, at, ext2) != 1) { f77_error("DOT_PRODUCT needs arrays of rank 1"); return f77_iconst(0); }
    }
    if (dim >= 0) {
        int d;
        d = f77_expr_at(A.from[dim], A.to[dim]);
        if (ex_ty != TY_INT || ex_log || h_kind[d] != HI_ICONST) {
            sprintf(m, "DIM= of %s is supported only as a constant", fname);
            f77_error(m);
            return f77_iconst(0);
        }
        if (nt != 1) {
            sprintf(m, "%s with DIM= of an array of rank above 1 gives an array, not a scalar", fname);
            f77_error(m);
            return f77_iconst(0);
        }
        if (h_val[d] != 1) { f77_error("a rank-1 array's DIM is the constant 1"); return f77_iconst(0); }
    } else if (wantloc) {
        sprintf(m, "%s without DIM= gives an array, not a scalar", fname);
        f77_error(m);
        return f77_iconst(0);
    }

    f77_red_begin(&R, in, fname);
    for (k = nt - 1; k >= 0; k--)
        f77_loop_begin(&lp[k], f77_iconst(0), hi_emit(HI_ADDI, TY_INT, ext[k], -1, -1, NULL), f77_iconst(1));
    {
        int c[8];
        for (k = 0; k < nt; k++) c[k] = hi_emit(HI_LOAD, TY_INT, lp[k].idx, -1, 0, NULL);
        f77_aex_enter(&asv, nt, c, ext);
    }
    {
        int p; int b_next; int x; int xhi; int xty; int xlog;
        b_next = hir_new_block();
        p = f77_red_count(&R);
        if (mask >= 0) {
            int c;
            int b_do;
            c = f77_expr_at(A.from[mask], A.to[mask]);
            if (ex_ty != TY_INT || !ex_log) { sprintf(m, "MASK= of %s needs a LOGICAL array", fname); f77_error(m); }
            b_do = hir_new_block();
            hi_emit(HI_BRC, TY_VOID, c, b_do, b_next, NULL);
            f77_cur_blk_live = 0;
            f77_begin_blk(b_do);
        }
        x = f77_expr_at(A.from[arr], A.to[arr]);
        xty = ex_ty; xhi = ex_hi; xlog = ex_log;
        if (in == IN_DOTP) {
            int y; int yhi; int yty; int ylog;
            y = f77_expr_at(A.from[arr2], A.to[arr2]);
            yty = ex_ty; yhi = ex_hi; ylog = ex_log;
            if (xlog != ylog) f77_error("DOT_PRODUCT of a LOGICAL and a numeric array");
            else if (xlog) {
                x = hi_emit(HI_AND, TY_INT, x, y, 0, NULL);
                xty = TY_INT;
            } else {
                if (xty == TY_CHAR || yty == TY_CHAR) f77_error("DOT_PRODUCT needs numeric or LOGICAL arrays");
                if (xty == TY_CPLX) xhi = hi_emit(HI_FNEG, TY_FLOAT, xhi, -1, 0, NULL);
                if (xty == TY_DCPLX) {
                    int re; int reh; int im; int imh;
                    re = f77_dcx_part(x, 0, &reh);
                    im = f77_dcx_part(x, 1, &imh);
                    im = f77_fp64_pair1("__fp64_neg", im, imh, &imh);
                    x = f77_dcx_make(re, reh, im, imh);
                }
                x = f77_binop(T_STAR, x, xty, xhi, y, yty, yhi);
                xty = ex_ty; xhi = ex_hi;
            }
        }
        f77_red_take(&R, x, xty, xhi, xlog, p, b_next);
        f77_goto_blk(b_next);
        f77_begin_blk(b_next);
    }
    f77_aex_leave(&asv);
    for (k = 0; k < nt; k++) f77_loop_end(&lp[k]);
    f77_scan_from(A.end);                    /* the scanner past the ')' */
    return f77_red_end(&R);
badarg:
    sprintf(m, "the arguments of %s are not ones it takes", fname);
    f77_error(m);
    ex_ty = TY_INT; ex_hi = -1; ex_log = 0;
    return f77_iconst(0);
}

/* SIZE, LBOUND, UBOUND (lx_t just past the '('): ([ARRAY=]a [, [DIM=]d]),
 * a an array, a section or another array expression.  A section's lower bounds are 1 and its upper
 * bounds its extents; an array's are its declared ones, but 1 and 0 for a
 * dimension of no elements (F90 13.13.52).  SIZE without DIM is the
 * product of the extents; LBOUND and UBOUND without it give an array,
 * refused.  d is any INTEGER: a select among the dimensions when it is
 * not a constant. */
static int f77_arr_inquiry1(int in);
static int f77_text_is_operand(int sy, int from, int to);
static int f77_text_is_char_operand(int sy, int from, int to);
static int f77_arr_inquiry(int in) {
    int mk; int r; int a0; int end;
    mk = f77_tfree_mark();
    a0 = (int)(lx_rts - lx_stmt);
    end = f77_match_paren(a0 - 1) - 1;
    if (f77_hoist(a0, &end)) f77_scan_from(a0);
    r = f77_arr_inquiry1(in);
    f77_tfree_to(mk);
    ex_ty = TY_INT; ex_hi = -1; ex_log = 0;
    return r;
}

static int f77_arr_inquiry1(int in) {
    F77Args A;
    int arr; int dim;
    int sy; int at;
    int lo[F77_MAX_RANK]; int hi[F77_MAX_RANK]; int ext[F77_MAX_RANK]; int v[F77_MAX_RANK];
    int idx[F77_MAX_RANK]; int trip[F77_MAX_RANK]; int st[F77_MAX_RANK];
    int k; int nt; int r; int section; int aexpr;
    char *fname;
    static char m[160];
    fname = in == IN_SIZE ? "SIZE" : in == IN_LBOUND ? "LBOUND" : "UBOUND";
    ex_ty = TY_INT; ex_hi = -1; ex_log = 0;
    if (!f77_intr_args(&A)) return f77_iconst(0);
    arr = -1; dim = -1;
    for (k = 0; k < A.n; k++) {
        if ((A.kw[k][0] == 0 && k == 0) || strcmp(A.kw[k], "ARRAY") == 0) { if (arr >= 0) goto badarg; arr = k; }
        else if ((A.kw[k][0] == 0 && k == 1) || strcmp(A.kw[k], "DIM") == 0) { if (dim >= 0) goto badarg; dim = k; }
        else goto badarg;
    }
    if (arr < 0) goto badarg;
    sy = f77_aex_first(A.from[arr], A.to[arr], &at);
    if (sy < 0) { sprintf(m, "%s needs an array", fname); f77_error(m); return f77_iconst(0); }
    aexpr = at != A.from[arr] || !(f77_sty[sy] == TY_CHAR ? f77_text_is_char_operand(sy, A.from[arr], A.to[arr])
                                                          : f77_text_is_operand(sy, A.from[arr], A.to[arr]));
    if (aexpr) {
        /* an array expression, SIZE(A + 1): its shape, as a section's
         * (lower bounds 1), and nothing of it evaluated */
        nt = f77_aex_shape(sy, at, ext);
        if (nt <= 0) return f77_iconst(0);
        section = 1;
        f77_scan_from(A.to[arr]);
    } else {
        f77_scan_from(at);
        f77_tok();
        section = lx_t == T_LP;
    }
    if (aexpr) {
        /* its extents, above */
    } else if (section) {
        f77_tok();
        if (f77_section_subs(sy, idx, trip, lo, hi, st) < 0) return f77_iconst(0);
        nt = 0;
        for (k = 0; k < f77_srank[sy]; k++)
            if (trip[k]) { ext[nt] = f77_extent(lo[k], hi[k], st[k]); nt = nt + 1; }
    } else {
        nt = f77_srank[sy];
        for (k = 0; k < nt; k++) {
            f77_dim_bounds(sy, k, &lo[k], &hi[k]);
            if (hi[k] >= 0) ext[k] = f77_extent(lo[k], hi[k], f77_iconst(1));
            else ext[k] = -1;
        }
    }
    if ((int)(lx_rts - lx_stmt) != A.to[arr]) { sprintf(m, "%s needs an array", fname); f77_error(m); return f77_iconst(0); }
    for (k = 0; k < nt; k++) {
        if (in == IN_SIZE) v[k] = ext[k];
        else if (section) v[k] = in == IN_LBOUND ? f77_iconst(1) : ext[k];
        else if (ext[k] < 0) v[k] = in == IN_LBOUND ? lo[k] : -1;
        else {
            int ne;
            ne = hi_emit(HI_SGT, TY_INT, ext[k], f77_iconst(0), 0, NULL);
            v[k] = f77_select(ne, in == IN_LBOUND ? lo[k] : hi[k], f77_iconst(in == IN_LBOUND ? 1 : 0));
        }
    }
    if (dim < 0) {
        if (in != IN_SIZE) {
            sprintf(m, "%s without DIM= gives an array, not a scalar", fname);
            f77_error(m);
            return f77_iconst(0);
        }
        r = f77_iconst(1);
        for (k = 0; k < nt; k++) {
            if (v[k] < 0) { f77_error("the size of an assumed-size array is not known"); return f77_iconst(0); }
            r = hi_emit(HI_MUL, TY_INT, r, v[k], 0, NULL);
        }
    } else {
        int d; int here;
        here = in == IN_SIZE ? f77_absent_arg(A.from[dim]) : -1;
        d = f77_expr_at(A.from[dim], A.to[dim]);
        f77_absent_done();
        if (ex_ty != TY_INT || ex_log) { sprintf(m, "DIM= of %s needs an INTEGER", fname); f77_error(m); return f77_iconst(0); }
        if (here >= 0) {
            /* SIZE(A, DIM) with DIM absent is SIZE(A) */
            int all;
            all = f77_iconst(1);
            for (k = 0; k < nt; k++) {
                if (v[k] < 0) { f77_error("the size of an assumed-size array is not known"); return f77_iconst(0); }
                all = hi_emit(HI_MUL, TY_INT, all, v[k], 0, NULL);
            }
            r = all;
            for (k = 0; k < nt; k++)
                r = f77_select(hi_emit(HI_AND, TY_INT, here, hi_emit(HI_SEQ, TY_INT, d, f77_iconst(k + 1), 0, NULL), 0, NULL), v[k], r);
            f77_scan_from(A.end);
            ex_ty = TY_INT; ex_hi = -1; ex_log = 0;
            return r;
        }
        if (h_kind[d] == HI_ICONST) {
            if (h_val[d] < 1 || h_val[d] > nt) { sprintf(m, "DIM= of %s is outside the array's rank", fname); f77_error(m); return f77_iconst(0); }
            r = v[h_val[d] - 1];
            if (r < 0) { f77_error("the last dimension of an assumed-size array has no upper bound"); return f77_iconst(0); }
        } else {
            r = f77_iconst(0);
            for (k = 0; k < nt; k++) {
                if (v[k] < 0) { f77_error("the last dimension of an assumed-size array has no upper bound"); return f77_iconst(0); }
                r = f77_select(hi_emit(HI_SEQ, TY_INT, d, f77_iconst(k + 1), 0, NULL), v[k], r);
            }
        }
    }
    f77_scan_from(A.end);
    ex_ty = TY_INT; ex_hi = -1; ex_log = 0;
    return r;
badarg:
    sprintf(m, "the arguments of %s are not ones it takes", fname);
    f77_error(m);
    return f77_iconst(0);
}

/* MERGE(TSOURCE, FSOURCE, MASK) (F90 13.13.70), elemental, lx_t just past
 * its '(': TSOURCE where MASK holds, else FSOURCE.  Both sources are
 * evaluated (as gfortran does), and they agree in type. */
static int f77_merge(void) {
    F77Args A;
    int it; int iff; int im; int k;
    int t; int thi; int tty; int tlog; int f; int fhi; int fty; int c; int slot; int b_t; int b_f; int b_j;
    int tlen; int tclen; int flen; int fclen; int tdt;
    ex_ty = TY_INT; ex_hi = -1; ex_log = 0;
    if (!f77_intr_args(&A)) return f77_iconst(0);
    it = -1; iff = -1; im = -1;
    for (k = 0; k < A.n; k++) {
        if ((A.kw[k][0] == 0 && k == 0) || strcmp(A.kw[k], "TSOURCE") == 0) it = k;
        else if ((A.kw[k][0] == 0 && k == 1) || strcmp(A.kw[k], "FSOURCE") == 0) iff = k;
        else if ((A.kw[k][0] == 0 && k == 2) || strcmp(A.kw[k], "MASK") == 0) im = k;
        else it = -2;
    }
    if (it < 0 || iff < 0 || im < 0) { f77_error("the arguments of MERGE are not ones it takes"); return f77_iconst(0); }
    t = f77_expr_at(A.from[it], A.to[it]);
    tty = ex_ty; thi = ex_hi; tlog = ex_log; tlen = ex_len; tclen = ex_clen; tdt = ex_dt;
    if (tty == TY_DERIVED) t = f77_dcx_arg(t);
    f = f77_expr_at(A.from[iff], A.to[iff]);
    fty = ex_ty; fhi = ex_hi; flen = ex_len; fclen = ex_clen;
    if (tty != fty || tlog != ex_log || (tty == TY_DERIVED && tdt != ex_dt)) {
        f77_error("MERGE's TSOURCE and FSOURCE differ in type");
        return f77_iconst(0);
    }
    if (tty == TY_DERIVED) f = f77_dcx_arg(f);
    if (tty == TY_CHAR && tclen >= 0 && fclen >= 0 && tclen != fclen) {
        f77_error("MERGE's TSOURCE and FSOURCE differ in length");
        return f77_iconst(0);
    }
    c = f77_expr_at(A.from[im], A.to[im]);
    if (ex_ty != TY_INT || !ex_log) { f77_error("MERGE's MASK is LOGICAL"); return f77_iconst(0); }
    /* one of the two, through a slot: a CHARACTER one's address (the two
     * of one length, F90 13.13.70), and a structure's */
    slot = f77_char_temp(16);
    b_t = hir_new_block(); b_f = hir_new_block(); b_j = hir_new_block();
    hi_emit(HI_BRC, TY_VOID, c, b_t, b_f, NULL);
    f77_cur_blk_live = 0;
    f77_begin_blk(b_t);
    if (tty == TY_CHAR || tty == TY_DERIVED) hi_emit(HI_STORE, TY_INT, slot, t, 0, NULL);
    else f77_store_at(slot, tty, t, tty, thi);
    f77_goto_blk(b_j);
    f77_begin_blk(b_f);
    if (tty == TY_CHAR || tty == TY_DERIVED) hi_emit(HI_STORE, TY_INT, slot, f, 0, NULL);
    else f77_store_at(slot, tty, f, tty, fhi);
    f77_goto_blk(b_j);
    f77_begin_blk(b_j);
    f77_scan_from(A.end);
    if (tty == TY_CHAR) {
        ex_ty = TY_CHAR; ex_hi = -1; ex_log = 0;
        ex_len = tclen >= 0 ? tlen : f77_select(c, tlen, flen);
        ex_clen = tclen;
        return hi_emit(HI_LOAD, HL_ADDR_TY, slot, -1, 0, NULL);
    }
    if (tty == TY_DERIVED) {
        ex_ty = TY_DERIVED; ex_dt = tdt; ex_hi = -1; ex_log = 0;
        return f77_dcx_mark(hi_emit(HI_ADDI, HL_ADDR_TY, hi_emit(HI_LOAD, HL_ADDR_TY, slot, -1, 0, NULL), -1, 0, NULL));
    }
    t = f77_load_at(slot, tty);
    ex_log = tlog;
    return t;
}

/* WHERE (Fortran 90).  The mask, the text [from, to), is evaluated once,
 * before any assignment (F90 7.5.3.2), into a heap temporary of its shape
 * (f77_where_tmp); each assignment then loops over its own shape, which
 * must be the mask's rank, and stores only the elements the mask holds
 * for -- ELSEWHERE's those it does not.  The right side is evaluated for
 * those elements only.
 *
 * Fortran 95's (7.5.3.2): a WHERE inside a WHERE (els 0, another
 * temporary: its mask evaluated where the outer one's assignments are
 * made, and nothing of it holds elsewhere), and ELSEWHERE (mask) (els 1,
 * the same temporary: the mask evaluated where no mask before it held,
 * and those elements divided again).  0 after an error. */
static int f77_where_mask(int from, int to, int els) {
    int sy; int at; int nt; int k; int n; int tmp; int pos;
    int ext[F77_MAX_RANK];
    F77AexSave asv;
    int args[3];
    F77Loop lp[F77_MAX_RANK];
    sy = f77_aex_first(from, to, &at);
    if (sy < 0) { f77_error("WHERE needs a LOGICAL array for its mask"); return 0; }
    nt = f77_aex_shape(sy, at, ext);
    if (nt <= 0) return 0;
    if (nt > 8) { f77_error("too many dimensions in an array expression"); return 0; }
    if (els) {
        if (!f77_where_conform(ext, nt, "the shapes of a WHERE's mask and its ELSEWHERE's do not conform")) return 0;
        tmp = f77_where_tmp;
    } else {
        if (f77_where_tmp >= 0 && f77_where_sp >= F77_MAX_WHERE) { f77_error("WHERE constructs nested too deep"); return 0; }
        if (f77_where_on() &&
            !f77_where_conform(ext, nt, "the shapes of a WHERE's mask and the mask of a WHERE inside it do not conform")) return 0;
        n = ext[0];
        for (k = 1; k < nt; k++) n = hi_emit(HI_MUL, TY_INT, n, ext[k], 0, NULL);
        args[0] = f77_iconst(0);
        args[1] = hi_emit(HI_MUL, TY_INT, n, f77_iconst(4), 0, NULL);
        args[2] = f77_iconst(0);
        tmp = f77_call_i("f77_allocate", 3, args);
    }
    pos = f77_int_temp();
    hi_emit(HI_STORE, TY_INT, pos, f77_iconst(0), 0, NULL);
    for (k = nt - 1; k >= 0; k--)
        f77_loop_begin(&lp[k], f77_iconst(0), hi_emit(HI_ADDI, TY_INT, ext[k], -1, -1, NULL), f77_iconst(1));
    {
        int c[8];
        int v; int p; int at; int b_skip;
        for (k = 0; k < nt; k++) c[k] = hi_emit(HI_LOAD, TY_INT, lp[k].idx, -1, 0, NULL);
        p = hi_emit(HI_LOAD, TY_INT, pos, -1, 0, NULL);
        hi_emit(HI_STORE, TY_INT, pos, hi_emit(HI_ADDI, TY_INT, p, -1, 1, NULL), 0, NULL);
        at = hi_emit(HI_ADD, HL_ADDR_TY, tmp, hi_emit(HI_MUL, TY_INT, p, f77_iconst(4), 0, NULL), 0, NULL);
        b_skip = -1;
        if (els) {
            /* an element no mask has held for yet: this one's to divide */
            int old; int b_do;
            old = hi_emit(HI_LOAD, TY_INT, at, -1, 0, NULL);
            hi_emit(HI_STORE, TY_INT, at, f77_iconst(0), 0, NULL);
            b_do = hir_new_block();
            b_skip = hir_new_block();
            hi_emit(HI_BRC, TY_VOID, hi_emit(HI_SEQ, TY_INT, old, f77_iconst(2), 0, NULL), b_do, b_skip, NULL);
            f77_cur_blk_live = 0;
            f77_begin_blk(b_do);
        } else if (f77_where_on()) {
            hi_emit(HI_STORE, TY_INT, at, f77_iconst(0), 0, NULL);
            b_skip = f77_where_guard(c, ext, nt);
            if (b_skip < 0) return 0;
        }
        f77_aex_enter(&asv, nt, c, ext);
        v = f77_expr_at(from, to);
        if (ex_ty != TY_INT || !ex_log) f77_error("WHERE needs a LOGICAL array for its mask");
        f77_aex_leave(&asv);
        hi_emit(HI_STORE, TY_INT, at,
                hi_emit(HI_SUB, TY_INT, f77_iconst(2), hi_emit(HI_SNE, TY_INT, v, f77_iconst(0), 0, NULL), 0, NULL), 0, NULL);
        if (b_skip >= 0) { f77_goto_blk(b_skip); f77_begin_blk(b_skip); }
    }
    for (k = 0; k < nt; k++) f77_loop_end(&lp[k]);
    if (els) return 1;
    if (f77_where_tmp >= 0) {
        int *w;
        w = f77_where_stk[f77_where_sp];
        w[0] = f77_where_tmp; w[1] = f77_where_want; w[2] = f77_where_depth; w[3] = f77_where_nt;
        for (k = 0; k < 8; k++) w[4 + k] = f77_where_ext[k];
        f77_where_sp = f77_where_sp + 1;
    }
    f77_where_tmp = tmp;
    f77_where_want = 1;
    f77_where_depth = f77_inline_depth;
    f77_where_nt = nt;
    for (k = 0; k < nt; k++) f77_where_ext[k] = ext[k];
    return 1;
}

/* The WHERE is over: its temporary freed, and the WHERE it was inside
 * the one in force again. */
static void f77_where_end(void) {
    int args[1];
    int k;
    if (f77_where_tmp < 0) return;
    args[0] = f77_where_tmp;
    f77_call_i("f77_dealloc_auto", 1, args);
    f77_where_tmp = -1;
    if (f77_where_sp > 0) {
        int *w;
        f77_where_sp = f77_where_sp - 1;
        w = f77_where_stk[f77_where_sp];
        f77_where_tmp = w[0]; f77_where_want = w[1]; f77_where_depth = w[2]; f77_where_nt = w[3];
        for (k = 0; k < 8; k++) f77_where_ext[k] = w[4 + k];
    }
}

static void f77_stmt_assign(void);
static int f77_vecsub_hoist(int from, int *to);

/* WHERE (mask) assignment, or WHERE (mask) opening the construct its
 * ELSEWHERE and END WHERE close. */
static void f77_stmt_where(void) {
    int after; int mk; int end; int ok;
    after = f77_match_paren(5);
    /* array-valued intrinsics in the mask, evaluated first (f77_hoist) */
    mk = f77_tfree_mark();
    end = after - 1;
    if (f77_hoist(6, &end)) after = f77_match_paren(5);
    ok = f77_where_mask(6, after - 1, 0);
    f77_tfree_to(mk);
    if (!ok) return;
    if (after == lx_stmt_len) {
        if (ctl_n >= F77_MAX_CTL) { f77_error("control nesting too deep"); return; }
        ctl_kind[ctl_n] = F77_CTL_WHERE;
        ctl_else[ctl_n] = 0;
        ctl_name[ctl_n][0] = 0;
        ctl_n = ctl_n + 1;
        lx_t = T_EOF;
        return;
    }
    {
        /* the assignment, moved to the front of the buffer, as a logical
         * IF's statement is */
        lx_stmt_keep_from(after);
        if (f77_classify() != S_ASSIGN) f77_error("a WHERE statement's statement is an array assignment");
        else f77_stmt_assign();
    }
    f77_where_end();
}

/* ELSEWHERE [(mask)] [name] */
static void f77_cname_match_opt(int k, char *nm, char *what);
static char *f77_name_tail(int off);
static void f77_stmt_elsewhere(void) {
    int after; char *nm;
    after = 9;
    if (ctl_else[ctl_n - 1]) { f77_error("an ELSEWHERE after the WHERE construct's ELSEWHERE with no mask"); return; }
    if (lx_stmt[9] == '(') {
        int mk; int end; int ok;
        after = f77_match_paren(9);
        mk = f77_tfree_mark();
        end = after - 1;
        if (f77_hoist(10, &end)) after = f77_match_paren(9);
        ok = f77_where_mask(10, after - 1, 1);
        f77_tfree_to(mk);
        if (!ok) return;
    } else {
        ctl_else[ctl_n - 1] = 1;
        f77_where_want = 2;
    }
    nm = f77_name_tail(after);
    if (!nm) { f77_error("unexpected text after ELSEWHERE"); return; }
    f77_cname_match_opt(ctl_n - 1, nm, "ELSEWHERE");
    lx_t = T_EOF;
}

static void f77_stmt_assign1(void);
static void f77_do_var_chk(int s);
static int f77_av_hoist(int from, int *to, int acon);
/* An assignment.  A vector subscript on its left that is an expression
 * is evaluated first (f77_vecsub_hoist), its temporary freed after. */
static void f77_stmt_assign(void) {
    int mk; int eq;
    mk = f77_tfree_mark();
    eq = f77_toplevel('=', 0);
    if (eq > 0) {
        int nerr0;
        nerr0 = f77_nerr;
        f77_vecsub_hoist(0, &eq);
        /* V((/ 6, 1 /)) = ...: a constructor as a vector subscript, from
         * the target's first '(' */
        if (f77_nerr == nerr0) {
            int p;
            p = 0;
            while (p < eq && lx_stmt[p] != '(') p = p + 1;
            if (p < eq) f77_av_hoist(p + 1, &eq, 1);
        }
        if (f77_nerr > nerr0) { lx_t = T_EOF; return; }
    }
    f77_stmt_assign1();
    f77_tfree_to(mk);
}

static void f77_stmt_assign1(void) {
    int s;
    int v;
    int vty;
    int addr;
    f77_scan_from(0);
    if (lx_t != T_NAME) { f77_error("expected variable on the left of ="); return; }
    s = f77_sym(lex_name);
    f77_do_var_chk(s);
    if (f77_sparam[s] || f77_sparr[s]) { f77_error("cannot assign to a PARAMETER"); return; }
    f77_tok();
    if (f77_sptr[s] && f77_srank[s] == 0) s = f77_ptr_deref(s);       /* its target */
    if (f77_sty[s] == TY_DERIVED && f77_desig_follows()) {
        int nerr0;
        nerr0 = f77_nerr;
        f77_sstored[s] = 1;
        s = f77_dt_desig(s);
        if (f77_nerr > nerr0) { lx_t = T_EOF; return; }
        if (f77_sptr[s] && f77_srank[s] == 0) s = f77_ptr_deref(s);
    }
    if (f77_sty[s] == TY_DERIVED) {
        /* a structure, or an element of an array of them: its bytes */
        int dt;
        dt = f77_sdt[s];
        f77_sstored[s] = 1;
        if (f77_srank[s] > 0 && lx_t != T_LP) { f77_array_assign(s, 1); return; }
        if (f77_srank[s] > 0 && f77_paren_has_colon()) { f77_tok(); f77_array_assign(s, 0); return; }
        if (f77_where_on()) { f77_error("a WHERE assigns to arrays, not to a scalar or an element"); return; }
        if (f77_srank[s] > 0) { f77_tok(); addr = f77_subscript_addr(s); }
        else addr = f77_sval[s];
        if (lx_t != T_ASSIGN) { f77_error("expected ="); return; }
        f77_tok();
        {
            /* array-valued references in a structure constructor's
             * values, evaluated first, as an array assignment's are */
            int rhs; int end; int mk;
            mk = f77_tfree_mark();
            rhs = (int)(lx_rts - lx_stmt);
            end = lx_stmt_len;
            if (f77_hoist(rhs, &end)) f77_scan_from(rhs);
            v = f77_expr();
            {
                int xo[F77_OPND_N];
                F77_OPND(xo, v);
                if (f77_asg_try(addr, TY_DERIVED, dt, -1, xo)) { f77_tfree_to(mk); return; }
            }
            if (ex_ty != TY_DERIVED || ex_dt != dt) { f77_error("a value of another type for a structure"); f77_tfree_to(mk); return; }
            f77_dt_assign(addr, v, dt);
            f77_tfree_to(mk);
        }
        return;
    }
    if (f77_sty[s] == TY_CHAR) {
        int dlen;
        if (f77_srank[s] > 0 && lx_t != T_LP) { f77_array_assign(s, 1); return; }
        if (f77_srank[s] > 0 && f77_paren_has_colon()) { f77_tok(); f77_array_assign(s, 0); return; }
        if (f77_where_on()) { f77_error("a WHERE assigns to arrays, not to a scalar or an element"); return; }
        addr = f77_char_ref(s);
        dlen = ex_len;
        if (lx_t != T_ASSIGN) { f77_error("expected ="); return; }
        f77_tok();
        v = f77_expr();
        if (ex_ty == TY_DERIVED) {
            int xo[F77_OPND_N];
            F77_OPND(xo, v);
            f77_sstored[s] = 1;
            if (f77_asg_try(addr, TY_CHAR, -1, dlen, xo)) return;
        }
        if (ex_ty != TY_CHAR) { f77_error("a CHARACTER variable needs a CHARACTER value"); return; }
        f77_sstored[s] = 1;
        f77_char_assign(addr, dlen, v, ex_len);
        return;
    }
    addr = f77_sval[s];
    if (lx_t == T_LP && f77_srank[s] > 0 && f77_paren_has_colon()) {
        f77_tok();
        f77_array_assign(s, 0);
        return;
    }
    if (lx_t != T_LP && f77_srank[s] > 0) {     /* A = e, the whole array (F90) */
        f77_array_assign(s, 1);
        return;
    }
    if (f77_where_on()) { f77_error("a WHERE assigns to arrays, not to a scalar or an element"); return; }
    if (lx_t == T_LP && f77_srank[s] > 0) {
        f77_tok();
        addr = f77_subscript_addr(s);
    }
    if (lx_t != T_ASSIGN) { f77_error("expected ="); return; }
    f77_tok();
    v = f77_expr();
    vty = ex_ty;
    /* a LOGICAL is assigned a LOGICAL value and a number a number (10.1,
     * 10.2): L = 2.5 and X = .TRUE. stored the bits converted */
    if (vty != TY_DERIVED && vty != TY_CHAR && f77_sty[s] != TY_CHAR && f77_sty[s] != TY_DERIVED &&
        (f77_sty[s] == TY_INT && f77_slog[s]) != (vty == TY_INT && ex_log) && !f77_nerr) {
        f77_error(f77_slog[s] ? "a LOGICAL variable is assigned a LOGICAL expression" : "a LOGICAL value for a numeric variable");
        return;
    }
    if (vty == TY_DERIVED) {
        /* a defined assignment's: into a temporary, then stored */
        int xo[F77_OPND_N]; int e;
        F77_OPND(xo, v);
        e = f77_asg_pick(f77_sym_gty(s), -1, 0, xo, 0);
        if (e < 0) { f77_error("a structure's value for a variable of another type"); return; }
        vty = f77_sty[s];
        v = f77_asg_value(e, vty, xo);
        f77_sstored[s] = 1;
    }
    if (addr == f77_sval[s] && f77_srank[s] == 0)
        f77_store_sym_val(s, v, vty, ex_hi);
    else
        f77_store_at(addr, f77_mty(s), v, vty, ex_hi);
}

static int f77_stf_find(char *nm) {
    int i;
    for (i = 0; i < f77_stf_n; i++)
        if (strcmp(f77_sname[f77_stf_sym[i]], nm) == 0) return i;
    return -1;
}

/* Is this S_ASSIGN statement a statement-function definition?  Shape:
 * an identifier, a parenthesised list ending exactly at the =, and a
 * name that is not an array (an array element assignment has the same
 * shape).  Records it and returns 1; returns 0 to let the assignment
 * path have it. */
static int f77_stf_define(void) {
    int i;
    int eq;
    int s;
    int n;
    int len;
    char nm[F77_MAX_NAME];

    i = 0;
    while (i < lx_stmt_len && (lx_isalpha(lx_stmt[i]) || lx_isdigit(lx_stmt[i]))) i = i + 1;
    if (i == 0 || i >= F77_MAX_NAME || i >= lx_stmt_len || lx_stmt[i] != '(') return 0;
    eq = f77_toplevel('=', 0);
    if (eq < 0 || f77_match_paren(i) != eq) return 0;
    memcpy(nm, lx_stmt, i);
    nm[i] = 0;
    s = f77_sym(nm);
    if (f77_srank[s] > 0 || f77_sarg[s] || f77_sparam[s]) return 0;
    if (f77_sty[s] == TY_CHAR) {
        /* C(1:3) = ... is a substring assignment, not a definition. */
        int k;
        int depth;
        depth = 0;
        for (k = i; k < eq; k++) {
            if (lx_stmt[k] == '(') depth = depth + 1;
            else if (lx_stmt[k] == ')') depth = depth - 1;
            else if (lx_stmt[k] == ':' && depth == 1) return 0;
        }
    }
    if (!f77_decls_open && f77_inline_depth == 0) return 0;
    if (f77_stf_n >= F77_MAX_STF) { f77_error("too many statement functions"); return 1; }

    f77_scan_from(i + 1);
    n = 0;
    while (lx_t == T_NAME) {
        if (n < F77_MAX_STF_ARGS) {
            strcpy(f77_stf_arg[f77_stf_n][n], lex_name);
            f77_stf_argty[f77_stf_n][n] = f77_sty[f77_sym(lex_name)];
            f77_stf_arglen[f77_stf_n][n] = f77_slen[f77_sym(lex_name)];
            f77_stf_arglog[f77_stf_n][n] = f77_slog[f77_sym(lex_name)];
        }
        n = n + 1;
        f77_tok();
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
    if (lx_t != T_RP) { f77_error("bad statement function dummy list"); return 1; }
    if (n > F77_MAX_STF_ARGS) { f77_error("too many statement function dummies"); return 1; }

    len = lx_stmt_len - (eq + 1);
    if (f77_stf_pool_n + len + 1 > F77_STF_POOL) { f77_error("statement function pool overflow"); return 1; }
    memcpy(f77_stf_pool + f77_stf_pool_n, lx_stmt + eq + 1, len);
    memcpy(f77_stf_pbrk + f77_stf_pool_n, lx_brk + eq + 1, len);
    f77_stf_sym[f77_stf_n] = s;
    f77_stf_nargs[f77_stf_n] = n;
    f77_stf_text[f77_stf_n] = f77_stf_pool_n;
    f77_stf_len[f77_stf_n] = len;
    f77_stf_pool_n = f77_stf_pool_n + len + 1;
    f77_stf_n = f77_stf_n + 1;
    lx_t = T_EOF;            /* the body is kept as text, parsed where it is used */
    return 1;
}

/* Reference: NAME(a1, ...) with the scanner on NAME. */
/* A CHARACTER actual of a statement function: its value is an address,
 * copied into a temporary of the dummy's length, blank-padded or cut
 * (F77 15.4.2), and the dummy bound to that.  Stored as a value it was
 * the address's low byte. */
static int f77_stf_char_arg(int dlen, int v, int vlen) {
    int s;
    s = f77_sym_temp(TY_CHAR);
    f77_sstored[s] = 1;
    if (dlen < 0) {              /* CHARACTER*(*): the actual itself */
        f77_slen[s] = -1;
        f77_slenv[s] = vlen;
        f77_sval[s] = v;
        return s;
    }
    f77_slen[s] = dlen;
    f77_sval[s] = f77_char_temp(dlen);
    f77_char_assign(f77_sval[s], f77_iconst(dlen), v, vlen);
    return s;
}

/* The statement and the token scanner on it, checkpointed: what reads
 * another statement's text in the middle of this one -- a statement
 * function's, a spliced callee's, a length the unit scan kept -- comes
 * back to this one's cursor and current token.  Restoring the buffer
 * alone is not enough: that is what broke ISQ(ISQ(2)), the outer call
 * resuming with a stale cursor. */
typedef struct {
    char stmt[F77_MAX_STMT];
    unsigned char brk[F77_MAX_STMT];
    int len;
    char *rp; char *rpe; char *rts; char *rte;
    int rcs; int ract;
    int t;
    char name[F77_MAX_NAME];
    int namelen;
    int ival;
    double dval;
    int sidx;
    int slen;
} F77LxSave;
static void f77_lx_save(F77LxSave *sv) {
    memcpy(sv->stmt, lx_stmt, lx_stmt_len + 1);
    memcpy(sv->brk, lx_brk, lx_stmt_len);
    sv->len = lx_stmt_len;
    sv->rp = lx_rp; sv->rpe = lx_rpe; sv->rts = lx_rts; sv->rte = lx_rte;
    sv->rcs = lx_rcs; sv->ract = lx_ract;
    sv->t = lx_t;
    memcpy(sv->name, lex_name, F77_MAX_NAME);
    sv->namelen = lex_namelen;
    sv->ival = lex_ival; sv->dval = lex_dval;
    sv->sidx = lex_sidx; sv->slen = lex_slen;
}
static void f77_lx_restore(F77LxSave *sv) {
    memcpy(lx_stmt, sv->stmt, sv->len + 1);
    memcpy(lx_brk, sv->brk, sv->len);
    lx_stmt_len = sv->len;
    lx_rp = sv->rp; lx_rpe = sv->rpe; lx_rts = sv->rts; lx_rte = sv->rte;
    lx_rcs = sv->rcs; lx_ract = sv->ract;
    lx_t = sv->t;
    memcpy(lex_name, sv->name, F77_MAX_NAME);
    lex_namelen = sv->namelen;
    lex_ival = sv->ival; lex_dval = sv->dval;
    lex_sidx = sv->sidx; lex_slen = sv->slen;
}

static int f77_stf_depth;      /* expansions in progress */
static int f77_stf_expand(int si) {
    int n;
    int k;
    int v;
    int vty;
    int vhi;
    int fs;
    int targs[F77_MAX_STF_ARGS];
    F77LxSave sv;

    f77_tok();
    if (lx_t != T_LP) { f77_error("statement function needs arguments"); return f77_iconst(0); }
    f77_tok();
    n = 0;
    if (lx_t != T_RP) {
        for (;;) {
            v = f77_expr(); vty = ex_ty; vhi = ex_hi;
            if (n < f77_stf_nargs[si] && f77_stf_argty[si][n] == TY_CHAR && vty == TY_CHAR) {
                targs[n] = f77_stf_char_arg(f77_stf_arglen[si][n], v, ex_len);
            } else if (n < f77_stf_nargs[si]) {
                targs[n] = f77_sym_temp(f77_stf_argty[si][n]);
                f77_slog[targs[n]] = f77_stf_arglog[si][n];
                f77_store_sym_val(targs[n], v, vty, vhi);
            }
            n = n + 1;
            if (lx_t != T_COMMA) break;
            f77_tok();
        }
    }
    if (lx_t != T_RP) f77_error("expected ) after statement function arguments");
    else f77_tok();
    if (n != f77_stf_nargs[si]) {
        f77_error("wrong number of statement function arguments");
        return f77_iconst(0);
    }
    if (f77_stfb_n + n > F77_MAX_STFB) { f77_error("statement functions nested too deep"); return f77_iconst(0); }
    /* one that references itself, or does through another (15.4.2), is
     * expanded without end: the compiler ran out of stack */
    if (f77_stf_depth >= 32) {
        f77_error("a statement function references itself");
        return f77_iconst(0);
    }
    f77_stf_depth = f77_stf_depth + 1;

    /* Checkpoint the statement and scanner, swap the definition in. */
    f77_lx_save(&sv);

    memcpy(lx_stmt, f77_stf_pool + f77_stf_text[si], f77_stf_len[si]);
    memcpy(lx_brk, f77_stf_pbrk + f77_stf_text[si], f77_stf_len[si]);
    lx_stmt_len = f77_stf_len[si];
    lx_stmt[lx_stmt_len] = 0;
    for (k = 0; k < n; k++) {
        strcpy(f77_stfb_name[f77_stfb_n], f77_stf_arg[si][k]);
        f77_stfb_sym[f77_stfb_n] = targs[k];
        f77_stfb_n = f77_stfb_n + 1;
    }
    f77_scan_from(0);
    v = f77_expr(); vty = ex_ty; vhi = ex_hi;
    if (lx_t != T_EOF) f77_error("junk after statement function expression");
    f77_stfb_n = f77_stfb_n - n;
    f77_stf_depth = f77_stf_depth - 1;

    f77_lx_restore(&sv);

    fs = f77_stf_sym[si];
    v = f77_cvt(v, &vhi, vty, f77_sty[fs]);
    ex_ty = f77_sty[fs];
    ex_log = f77_slog[fs];
    ex_hi = vhi;
    return v;
}

/* ASSIGN label TO var -- the label number is the variable's value. */
static void f77_stmt_assign_label(int skip) {
    int lab;
    int s;
    f77_scan_from(skip);
    if (lx_t != T_ICON) { f77_error("ASSIGN needs a statement label"); return; }
    lab = lex_ival;
    f77_tok();
    /* Blanks are gone: "TO M" arrives as the one name TOM. */
    if (lx_t != T_NAME || lex_name[0] != 'T' || lex_name[1] != 'O') {
        f77_error("ASSIGN needs TO");
        return;
    }
    if (lex_name[2] == 0) {
        f77_tok();
        if (lx_t != T_NAME) { f77_error("ASSIGN needs a variable"); return; }
        s = f77_sym(lex_name);
    } else {
        s = f77_sym(lex_name + 2);
    }
    f77_tok();
    f77_store_sym_val(s, f77_iconst(lab), TY_INT, -1);
    f77_deleted("ASSIGN");
}

/* A FORMAT named by an ASSIGNed variable: pick the format text at run
 * time by comparing the value against every FORMAT label of the unit
 * (a branchless select chain -- the unit has a handful). */
static int f77_fmt_dyn;
static int f77_fmt_dyn_len;    /* HIR length of a CHARACTER format (-3) */

/* The unit of a WRITE/READ control list.  A CHARACTER entity makes it
 * an internal file: f77_io_int is set with the record length and count
 * (an unsubscripted CHARACTER array is one record per element). */
static int f77_io_int;
static int f77_io_int_len;
static int f77_io_int_nrec;
static int f77_io_unf;         /* unformatted statement in progress */
static int f77_io_unit_expr(void) {
    int v;
    int nrec;
    nrec = 1;
    f77_io_int = 0;
    if (lx_t == T_NAME) {
        int us;
        int after;
        us = f77_sym(lex_name);
        after = (int)(lx_rte - lx_stmt);
        if (f77_sty[us] == TY_CHAR && f77_srank[us] > 0 &&
            (after >= lx_stmt_len || lx_stmt[after] != '('))
            nrec = f77_sym_nelem(us);
    }
    v = f77_expr();
    if (ex_ty == TY_CHAR) {
        f77_io_int = 1;
        f77_io_int_len = ex_len;
        f77_io_int_nrec = f77_iconst(nrec);
        return v;
    }
    f77_is_integer("a unit");
    return f77_cvt(v, &ex_hi, ex_ty, TY_INT);
}

static int f77_fmt_dyn_addr(int v) {
    int i;
    int acc;
    int c;
    int fa;
    acc = f77_iconst(0);
    for (i = 0; i < f77_nformat; i++) {
        if (f77_funit[i] != f77_text_unit()) continue;
        fa = hi_emit(HI_SADDR, HL_ADDR_TY, -1, -1, f77_fstr[i], NULL);
        c = hi_emit(HI_SEQ, TY_INT, v, f77_iconst(f77_flabel[i]), 0, NULL);
        acc = f77_select(c, fa, acc);
    }
    return acc;
}

/* A dimension bound: a signed integer constant.  F77 allows constant
 * expressions here; only literals and negation are accepted so far. */
static void f77_cexpr(void);
static int    f77_cx_ty;
static int    f77_cx_i;
static int f77_dim_bound(void) {
    f77_cexpr();
    if (f77_cx_ty != TY_INT) { f77_error("dimension bound must be an integer constant"); return 1; }
    return f77_cx_i;
}

/* --- constant expressions (PARAMETER, DATA, dimension bounds) --------
 *
 * Evaluated at compile time on the host -- f77 is a cross-compiler in
 * the ordinary universe, so host doubles are the sanctioned tool.  The
 * value is carried as (type, ival, dval): integer arithmetic stays
 * exact in ival, anything real is done in dval, and mixed operands
 * promote the usual way. */
static int    f77_cx_ty;
static int    f77_cx_i;
static double f77_cx_d;
static int    f77_cx_sidx;   /* TY_CHAR: string index; f77_cx_i is the length */
static double f77_cx_d2;     /* TY_CPLX: the imaginary part (f77_cx_d is the real) */
static unsigned long long f77_cx_u;   /* TY_HEXC: the constant's bits */
#define F77_MAX_CXB 8
static char f77_cxb_name[F77_MAX_CXB][F77_MAX_NAME];
static int  f77_cxb_val[F77_MAX_CXB];
static int  f77_cxb_n;

/* Constant values in a list: an array constructor's, a PARAMETER
 * array's (f77_sparr_at indexes the pool). */
typedef struct { int ty; int i; int sidx; double d; double d2; unsigned long long u;
                 int boff; int sty; int snar; int slen; } F77Cx;      /* boff..: a structure PARAMETER's component */
static F77Cx *f77_cxp; static int f77_cxp_n; static int f77_cxp_cap;
static void f77_cx_save(F77Cx *c) { c->ty = f77_cx_ty; c->i = f77_cx_i; c->sidx = f77_cx_sidx; c->d = f77_cx_d; c->d2 = f77_cx_d2; c->u = f77_cx_u; }
static void f77_cx_load(F77Cx *c) { f77_cx_ty = c->ty; f77_cx_i = c->i; f77_cx_sidx = c->sidx; f77_cx_d = c->d; f77_cx_d2 = c->d2; f77_cx_u = c->u; }
static int f77_cxp_push(void) {
    if (f77_cxp_n >= f77_cxp_cap) {
        f77_cxp_cap = f77_cxp_cap ? f77_cxp_cap * 2 : 1024;
        f77_cxp = (F77Cx *)realloc(f77_cxp, (size_t)f77_cxp_cap * sizeof(F77Cx));
        if (!f77_cxp) { fdputs("f77: out of memory\n", 2); exit(1); }
    }
    f77_cx_save(&f77_cxp[f77_cxp_n]);
    return f77_cxp_n++;
}

static void f77_cexpr(void);

/* A complex type: COMPLEX or COMPLEX*16.  The imaginary part is f77_cx_d2. */
static int f77_iscx(int ty) { return ty == TY_CPLX || ty == TY_DCPLX; }

/* A complex constant's part, as its own type makes it: a REAL part is
 * rounded to single precision, an INTEGER or DOUBLE PRECISION one kept
 * (the evaluator holds every value as a double).  The constant is
 * COMPLEX*16 when a part is DOUBLE PRECISION, as gfortran has it --
 * (0.1D0, 0.2) is the double 0.1 and the single 0.2 widened. */
static double f77_cx_part(double d, int ty) { return ty == TY_FLOAT ? (double)(float)d : d; }

/* The evaluator holds every value as a double, but a REAL or COMPLEX one is
 * single precision: rounded as each literal is read and after each
 * operation, as the arithmetic at run time rounds it.  Without this,
 * PARAMETER (D = 1.0/3.0) gave a DOUBLE PRECISION D the double third,
 * not the REAL third widened, and DATA D /0.1/ the double 0.1, where F77
 * converts the REAL constant (gfortran: 0.10000000149011612). */
static void f77_cx_round(void) {
    if (f77_cx_ty == TY_FLOAT) f77_cx_d = (double)(float)f77_cx_d;
    else if (f77_cx_ty == TY_CPLX) {
        f77_cx_d = (double)(float)f77_cx_d;
        f77_cx_d2 = (double)(float)f77_cx_d2;
    }
}
static void f77_cpower(void);
static int f77_cx_promote(int a, int b);

/* The unit scan's constant expressions (f77_scan_mode): a kind before the
 * unit is compiled -- REAL(WP) :: F types FUNCTION F's result, which its
 * callers and its own binding need -- with names from the scan's table of
 * the unit's INTEGER named constants, and errors not reported but
 * remembered (f77_scan_bad): what the scan cannot tell, the compilation
 * will, or refuse. */
#define F77_MAX_SK 256
static char f77_sk_name[F77_MAX_SK][F77_MAX_NAME];
static int f77_sk_val[F77_MAX_SK];
static int f77_sk_own[F77_MAX_SK];     /* the unit whose constant it is */
static int f77_sk_ok[F77_MAX_SK];      /* 0: a constant of the unit the scan has no value for */
static int f77_sk_n;
static int f77_sk_unit = -1;
static int f77_scan_local(int unit, char *nm);
/* A name's value: the unit's own constant, else its host's -- unless the
 * unit has a dummy or a declaration of that name, which hides the host's.
 * One host up and no further: what a host in between declares, the scan
 * did not keep, and the compilation tells what the scan cannot.  What the
 * unit's own USEs hide, the scan cannot know either: a unit told by its
 * host is marked (f77_uhosted), and the compilation checks its result. */
static int f77_scan_const(char *nm, int *v) {
    int i; int h;
    *v = 0;
    if (f77_scan_mode == 2) {            /* f77_len_text: the compilation's names */
        i = f77_sym_find(nm);
        if (i < 0 || !f77_sparam[i] || f77_sty[i] != TY_INT || f77_slog[i] || f77_srank[i] > 0) return 0;
        *v = f77_spival[i];
        return 1;
    }
    for (i = f77_sk_n - 1; i >= 0; i--)
        if (f77_sk_own[i] == f77_sk_unit && strcmp(f77_sk_name[i], nm) == 0) {
            if (f77_sk_ok[i]) *v = f77_sk_val[i];
            return f77_sk_ok[i];
        }
    h = f77_sk_unit >= 0 ? f77_uhost[f77_sk_unit] : -1;
    if (h < 0 || f77_scan_local(f77_sk_unit, nm)) return 0;
    for (i = f77_sk_n - 1; i >= 0; i--)
        if (f77_sk_own[i] == h && strcmp(f77_sk_name[i], nm) == 0) {
            if (f77_sk_ok[i]) { *v = f77_sk_val[i]; f77_uhosted[f77_sk_unit] = 1; }
            return f77_sk_ok[i];
        }
    return 0;
}
/* The table holds the unit's constants and its hosts': a new unit keeps
 * its hosts' and drops the rest. */
static void f77_scan_begin(int unit) {
    int i; int n; int u;
    if (f77_sk_unit == unit) return;
    n = 0;
    for (i = 0; i < f77_sk_n; i++) {
        u = f77_uhost[unit];
        while (u >= 0 && u != f77_sk_own[i]) u = f77_uhost[u];
        if (u < 0) continue;
        if (n != i) {
            strcpy(f77_sk_name[n], f77_sk_name[i]);
            f77_sk_val[n] = f77_sk_val[i];
            f77_sk_own[n] = f77_sk_own[i];
            f77_sk_ok[n] = f77_sk_ok[i];
        }
        n = n + 1;
    }
    f77_sk_n = n;
    f77_sk_unit = unit;
}
/* A constant of the unit: its value, or (ok 0) only that the unit has a
 * constant of that name, which hides its host's.  A full table forgets
 * the hosts: nothing is told that might be wrong. */
static void f77_scan_const_add(int unit, char *nm, int v, int ok) {
    f77_scan_begin(unit);
    if (f77_sk_n >= F77_MAX_SK) { f77_sk_n = 0; return; }
    strcpy(f77_sk_name[f77_sk_n], nm);
    f77_sk_val[f77_sk_n] = v;
    f77_sk_own[f77_sk_n] = unit;
    f77_sk_ok[f77_sk_n] = ok;
    f77_sk_n = f77_sk_n + 1;
}

/* The type a kind type parameter (Fortran 90) gives a base type, as
 * gfortran numbers them: REAL 4 and 8, COMPLEX 4 and 8 (its parts'),
 * INTEGER and LOGICAL 4.  -1 for one this compiler has not. */
static int f77_kind_ty(int ty, int k) {
    if (ty == TY_FLOAT || ty == TY_DOUBLE) return k == 4 ? TY_FLOAT : k == 8 ? TY_DOUBLE : -1;
    if (ty == TY_CPLX || ty == TY_DCPLX) return k == 4 ? TY_CPLX : k == 8 ? TY_DCPLX : -1;
    if (ty == TY_INT) return k == 4 ? TY_INT : -1;
    if (ty == TY_CHAR) return k == 1 ? TY_CHAR : -1;
    return -1;
}
/* KIND of a value of type ty. */
static int f77_ty_kind(int ty) {
    return ty == TY_DOUBLE || ty == TY_DCPLX ? 8 : ty == TY_CHAR ? 1 : 4;
}

/* The [, KIND=k] that may close CEILING, FLOOR and NINT (Fortran 95; NINT's
 * is Fortran 90's): one kind of INTEGER here.  0 after an error. */
static int f77_int_kind_arg(void) {
    int k;
    if (lx_t != T_COMMA) return 1;
    f77_tok();
    if (lx_t == T_NAME && strcmp(lex_name, "KIND") == 0 && lx_rp < lx_rpe && *lx_rp == '=') { f77_tok(); f77_tok(); }
    if (!f77_const_int(&k) || f77_kind_ty(TY_INT, k) < 0) { f77_error("this kind is not supported"); return 0; }
    return 1;
}

/* A kind selector after a type keyword, lx_t at its '(': (n) or
 * (KIND=n), n a constant expression.  The type it makes, -1 after an
 * error.  DOUBLE PRECISION has none. */
static void f77_cexpr(void);
static int f77_kind_sel(int ty) {
    int r;
    char m[80];
    f77_tok();                                   /* ( */
    if (lx_t == T_NAME && strcmp(lex_name, "KIND") == 0 && lx_rp < lx_rpe && *lx_rp == '=') { f77_tok(); f77_tok(); }
    f77_cexpr();
    if (f77_cx_ty != TY_INT) { f77_error("a kind is an INTEGER constant"); return -1; }
    if (lx_t != T_RP) { f77_error("expected ) after a kind"); return -1; }
    f77_tok();
    if (ty == TY_DOUBLE) { f77_error("DOUBLE PRECISION takes no kind"); return -1; }
    r = f77_kind_ty(ty, f77_cx_i);
    if (r < 0) {
        sprintf(m, "kind %d of this type is not supported", f77_cx_i);
        f77_error(m);
    }
    return r;
}

/* An INTEGER constant expression: 1 and its value, else 0. */
static int f77_const_int(int *v) {
    f77_cexpr();
    *v = f77_cx_i;
    return f77_cx_ty == TY_INT;
}

/* f77_kind_sel in the unit scan: the type, or -2 when the scan cannot
 * tell (a name not in its table, or a kind not supported -- which the
 * compilation reports). */
static int f77_scan_kind_sel(int ty) {
    int r;
    f77_scan_mode = 1;
    f77_scan_bad = 0;
    r = f77_kind_sel(ty);
    f77_scan_mode = 0;
    return f77_scan_bad || r < 0 ? -2 : r;
}

/* A FUNCTION header's CHARACTER length, f77_hdr_clen -2: *(n), (n),
 * (LEN=n), n a constant expression or *. */
static int f77_char_len(void);
static int f77_char_sel(void);
static int f77_hdr_char_len(void) {
    f77_scan_from(f77_hdr_clen_off);
    return lx_t == T_LP && f77_hdr_clen_off > 0 && lx_stmt[f77_hdr_clen_off - 1] != '*' ? f77_char_sel() : f77_char_len();
}
/* A CHARACTER length in the unit scan, by `how`: 0 f77_char_len, 1
 * f77_char_sel, 2 a FUNCTION header's.  The length, -1 for *, or
 * F77_LEN_PEND where the scan cannot tell -- a name that is not in its
 * table, which the compilation has.  A length with names in it leaves its
 * text in `text` for the compilation to evaluate (f77_len_text) where the
 * names are known -- unit u's host, or u after its USEs -- and to hold
 * what the scan told to.  No text when a name in it is u's own (a dummy,
 * or declared there: that one is not the host's) or it is too long; then
 * u's own statement tells, when it is compiled.  Nothing is reported: the
 * compilation reads the statement again. */
static int f77_scan_clen(int how, int u, char *text) {
    int l; int i; int n; int names;
    char nm[F77_MAX_NAME];
    text[0] = 0;
    f77_clen_a = -1;
    f77_scan_mode = 1;
    f77_scan_bad = 0;
    l = how == 2 ? f77_hdr_char_len() : how ? f77_char_sel() : f77_char_len();
    f77_scan_mode = 0;
    if (f77_scan_bad) l = F77_LEN_PEND;
    if (f77_clen_a < 0 || f77_clen_b - f77_clen_a >= F77_MAX_LTEXT) return l;
    names = 0;
    i = f77_clen_a;
    while (i < f77_clen_b) {
        if (!lx_isalpha(lx_stmt[i])) { i = i + 1; continue; }
        n = 0;
        while (i < f77_clen_b && (lx_isalpha(lx_stmt[i]) || lx_isdigit(lx_stmt[i]) || lx_stmt[i] == '_')) {
            if (n < F77_MAX_NAME - 1) nm[n++] = lx_stmt[i];
            i = i + 1;
        }
        nm[n] = 0;
        if (f77_scan_local(u, nm)) return l;
        names = 1;
    }
    if (names) {
        memcpy(text, lx_stmt + f77_clen_a, f77_clen_b - f77_clen_a);
        text[f77_clen_b - f77_clen_a] = 0;
    }
    return l;
}
/* The length that text is, with the names here: its value, or -1 when it
 * is not a constant of them.  Quietly -- the caller knows what to say. */
static int f77_len_text(char *text) {
    F77LxSave sv;
    int l;
    f77_lx_save(&sv);
    lx_stmt_len = (int)strlen(text);
    memcpy(lx_stmt, text, lx_stmt_len + 1);
    memset(lx_brk, 0, lx_stmt_len + 1);
    f77_scan_mode = 2;
    f77_scan_bad = 0;
    f77_scan_from(0);
    f77_cexpr();
    f77_scan_mode = 0;
    l = (!f77_scan_bad && lx_t == T_EOF && f77_cx_ty == TY_INT && f77_cx_i >= 0) ? f77_cx_i : -1;
    f77_lx_restore(&sv);
    return l;
}
/* A FUNCTION header's kind selector that is one name, (WP) or (KIND=WP):
 * 1 and the name. */
static int f77_hdr_kind_name(char *nm) {
    int i; int n;
    i = f77_hdr_kind_off + 1;
    if (lx_stmt_len - i > 5 && strncmp(lx_stmt + i, "KIND=", 5) == 0) i = i + 5;
    n = 0;
    if (i >= lx_stmt_len || !lx_isalpha(lx_stmt[i])) return 0;
    while (i < lx_stmt_len && (lx_isalpha(lx_stmt[i]) || lx_isdigit(lx_stmt[i]) || lx_stmt[i] == '_')) { if (n < F77_MAX_NAME - 1) nm[n++] = lx_stmt[i]; i = i + 1; }
    nm[n] = 0;
    return i < lx_stmt_len && lx_stmt[i] == ')';
}
/* The type that kind, an INTEGER named constant, gives ty: -1 when the
 * name is no such constant here (said when say), or its kind is not
 * supported (said). */
static int f77_kind_named(int ty, char *nm, int say) {
    int s; int r;
    char m[F77_MAX_NAME + 80];
    s = f77_sym_find(nm);
    if (s < 0 || !f77_sparam[s] || f77_sty[s] != TY_INT) {
        if (say) { sprintf(m, "the kind %s of a FUNCTION's result is not an INTEGER named constant here", nm); f77_error(m); }
        return -1;
    }
    r = f77_kind_ty(ty, f77_spival[s]);
    if (r < 0) { sprintf(m, "kind %d of this type is not supported", f77_spival[s]); f77_error(m); }
    return r;
}

/* The inquiry intrinsics (Fortran 90), by the argument's type alone:
 * HUGE TINY EPSILON (of the argument's type), and KIND RADIX DIGITS
 * MINEXPONENT MAXEXPONENT PRECISION RANGE (INTEGER) -- gfortran's numbers;
 * RANGE and PRECISION of a COMPLEX are its parts'.  The result's type
 * with its value in *iv and *dv; -1 when nm is none of them, -2 after an
 * error.  The constant evaluator and expressions share it. */
static int f77_is_inquiry(char *nm) {
    static const char *names[] = { "HUGE", "TINY", "EPSILON", "KIND", "RADIX", "DIGITS", "MINEXPONENT",
                                   "MAXEXPONENT", "PRECISION", "RANGE", "BIT_SIZE", 0 };
    int k;
    for (k = 0; names[k]; k++) if (strcmp(nm, names[k]) == 0) return 1;
    return 0;
}
static int f77_inquiry(char *nm, int t, int *iv, double *dv) {
    int dbl;
    *iv = 0;
    *dv = 0.0;
    if (!f77_is_inquiry(nm)) return -1;
    dbl = t == TY_DOUBLE || t == TY_DCPLX;
    if (nm[0] == 'H' || nm[0] == 'T' || nm[0] == 'E') {
        int big;
        big = nm[0] == 'H';
        if (t == TY_INT && big) { *iv = 2147483647; *dv = 2147483647.0; return TY_INT; }
        if (t == TY_FLOAT) *dv = big ? 3.4028234663852886e38 : nm[0] == 'T' ? 1.1754943508222875e-38 : 1.1920928955078125e-07;
        else if (t == TY_DOUBLE) *dv = big ? 1.7976931348623157e308 : nm[0] == 'T' ? 2.2250738585072014e-308 : 2.220446049250313e-16;
        else { f77_error("HUGE, TINY and EPSILON need a REAL or DOUBLE PRECISION argument (HUGE an INTEGER too)"); return -2; }
        return t;
    }
    if (strcmp(nm, "KIND") == 0) *iv = f77_ty_kind(t);
    else if (strcmp(nm, "BIT_SIZE") == 0) {
        if (t != TY_INT) { f77_error("BIT_SIZE needs an INTEGER argument"); return -2; }
        *iv = 32;
    }
    else if (t == TY_CHAR) { f77_error("this inquiry needs a numeric argument"); return -2; }
    else if (strcmp(nm, "RADIX") == 0) *iv = 2;
    else if (t == TY_INT) {
        if (strcmp(nm, "DIGITS") == 0) *iv = 31;
        else if (strcmp(nm, "RANGE") == 0) *iv = 9;
        else { f77_error("this inquiry needs a REAL or COMPLEX argument"); return -2; }
    } else if (strcmp(nm, "DIGITS") == 0) *iv = dbl ? 53 : 24;
    else if (strcmp(nm, "MINEXPONENT") == 0) *iv = dbl ? -1021 : -125;
    else if (strcmp(nm, "MAXEXPONENT") == 0) *iv = dbl ? 1024 : 128;
    else if (strcmp(nm, "PRECISION") == 0) *iv = dbl ? 15 : 6;
    else *iv = dbl ? 307 : 37;
    *dv = (double)*iv;
    return TY_INT;
}

/* A number with a kind suffix, just scanned (the lexer's lx_kind_hook):
 * the suffix is digits or an INTEGER named constant, and a REAL constant
 * of kind 8 becomes DOUBLE PRECISION -- its value was read in double
 * precision already. */
static void f77_kind_lit(void) {
    char nm[F77_MAX_NAME];
    char m[F77_MAX_NAME + 96];          /* the message and a name of any length (96 was overrun) */
    int k;
    strcpy(nm, lex_kind);
    lex_kind[0] = 0;
    if (lx_isdigit(nm[0])) k = atoi(nm);
    else if (f77_scan_mode) {
        if (!f77_scan_const(nm, &k)) { f77_scan_bad = 1; return; }
    } else {
        int s;
        s = f77_sym_find(nm);
        if (s < 0 || !f77_sparam[s] || f77_sty[s] != TY_INT) {
            sprintf(m, "the kind of a constant must be digits or an INTEGER named constant, not %s", nm);
            f77_error(m);
            return;
        }
        k = f77_spival[s];
    }
    if (lx_t == T_TRUE || lx_t == T_FALSE) {
        /* LOGICAL has kind 4 alone (LOGICAL*1 is a width, no kind) */
        if (k != 4) { sprintf(m, "LOGICAL kind %d is not supported", k); f77_error(m); }
        return;
    }
    if (lx_t == T_DCON) { f77_error("a constant has a D exponent and a kind both"); return; }
    if (f77_kind_ty(lx_t == T_ICON ? TY_INT : TY_FLOAT, k) < 0) {
        sprintf(m, "%s kind %d is not supported", lx_t == T_ICON ? "INTEGER" : "REAL", k);
        f77_error(m);
        return;
    }
    if (lx_t == T_RCON && k == 8) lx_t = T_DCON;
    else if (lx_t == T_RCON) lex_dval = lex_fdval;    /* rounded once, to a float */
    if (lx_t != T_ICON) f77_real_fits();
}

/* An intrinsic in a constant expression (Fortran 90 initialization
 * expressions: elemental intrinsics of constants, and the inquiries):
 * HUGE TINY EPSILON, DCMPLX CMPLX, DBLE REAL INT NINT ABS, MAX MIN MOD,
 * LEN.
 * lx_t is the name, '(' next.  0 when the name is none of these (or is an
 * array of the unit): the caller goes on as before. */
static int f77_cintrinsic(void);
/* An INTEGER intrinsic of constants, as an executable reference sees it. */
static int f77_cintrinsic_int(void) { f77_cintrinsic(); return f77_cx_i; }
static int f77_cintrinsic(void) {
    static const char *names[] = { "HUGE", "TINY", "EPSILON", "DCMPLX", "CMPLX", "DBLE", "REAL",
                                   "INT", "NINT", "ABS", "MAX", "MIN", "MOD", "KIND", "RADIX", "DIGITS",
                                   "MINEXPONENT", "MAXEXPONENT", "PRECISION", "RANGE", "SELECTED_REAL_KIND",
                                   "SELECTED_INT_KIND", "SQRT", "CEILING", "FLOOR", "LEN", 0 };
    char nm[F77_MAX_NAME];
    int ty[8]; int iv[8]; double dv[8]; double d2[8];
    char kw[8][8];
    int n;
    int k;
    int s;
    int rty;
    if (strcmp(lex_name, "LEN") == 0 && f77_csym_find(lex_name) < 0 && !f77_scan_mode) {
        /* of a CHARACTER variable whose length is a constant: the inquiry
         * (F90 7.1.6.1), LEN(C) alone; a constant's is below */
        int i; int a; char vn[F77_MAX_NAME];
        i = (int)(lx_rp - lx_stmt) + 1;
        a = 0;
        while (i < lx_stmt_len && (lx_isalpha(lx_stmt[i]) || lx_isdigit(lx_stmt[i]) || lx_stmt[i] == '_')) { if (a < F77_MAX_NAME - 1) vn[a++] = lx_stmt[i]; i = i + 1; }
        vn[a] = 0;
        a = a > 0 && i < lx_stmt_len && lx_stmt[i] == ')' ? f77_csym_find(vn) : -1;
        if (a >= 0 && f77_sty[a] == TY_CHAR && !f77_sparam[a] && !f77_sparr[a]) {
            if (f77_slen[a] <= 0 || f77_slenv[a] >= 0) { f77_error("LEN in a constant expression needs a CHARACTER length that is a constant"); return 1; }
            f77_tok(); f77_tok(); f77_tok(); f77_tok();
            f77_cx_ty = TY_INT; f77_cx_i = f77_slen[a]; f77_cx_d = (double)f77_cx_i;
            return 1;
        }
    }
    if ((strcmp(lex_name, "SIZE") == 0 || strcmp(lex_name, "LBOUND") == 0 || strcmp(lex_name, "UBOUND") == 0) &&
        f77_csym_find(lex_name) < 0 && !f77_scan_mode) {
        /* an array of constant shape's (F90 7.1.6.1): SIZE, LBOUND and
         * UBOUND with DIM= or of rank 1 */
        int a; int d; int which;
        which = lex_name[0];
        f77_tok(); f77_tok();
        if (lx_t == T_NAME && strcmp(lex_name, "ARRAY") == 0 && lx_rp < lx_rpe && *lx_rp == '=') { f77_tok(); f77_tok(); }
        a = lx_t == T_NAME ? f77_csym_find(lex_name) : -1;
        if (a < 0 || f77_srank[a] == 0 || f77_adjustable(a) || f77_sassz[a] || f77_salloc[a] || f77_sashape[a] || f77_sptr[a]) {
            f77_error("SIZE, LBOUND or UBOUND in a constant expression needs an array of constant shape");
            f77_cx_ty = TY_INT; f77_cx_i = 1; f77_cx_d = 1.0;
            return 1;
        }
        f77_tok();
        d = -1;
        if (lx_t == T_COMMA) {
            f77_tok();
            if (lx_t == T_NAME && strcmp(lex_name, "DIM") == 0 && lx_rp < lx_rpe && *lx_rp == '=') { f77_tok(); f77_tok(); }
            f77_cexpr();
            d = f77_cx_i - 1;
            if (d < 0 || d >= f77_srank[a]) { f77_error("DIM= is outside the array's rank"); d = 0; }
        }
        if (lx_t != T_RP) f77_error("expected ) after an intrinsic's arguments"); else f77_tok();
        if (d < 0 && which != 'S' && f77_srank[a] != 1) { f77_error("LBOUND or UBOUND of an array without DIM= is an array"); d = 0; }
        if (d < 0 && which != 'S') d = 0;
        f77_cx_ty = TY_INT;
        if (which == 'S') {
            if (d < 0) f77_cx_i = f77_sym_nelem(a);
            else f77_cx_i = f77_sext[a][d];
        } else f77_cx_i = which == 'L' ? f77_slo[a][d] : f77_slo[a][d] + f77_sext[a][d] - 1;
        f77_cx_d = (double)f77_cx_i;
        return 1;
    }
    for (k = 0; names[k]; k++) if (strcmp(lex_name, names[k]) == 0) break;
    if (!names[k]) return 0;
    s = f77_csym_find(lex_name);
    if (s >= 0 && (f77_srank[s] > 0 || f77_sparam[s])) return 0;
    strcpy(nm, lex_name);
    f77_tok();                                   /* the name */
    f77_tok();                                   /* ( */
    n = 0;
    while (lx_t != T_RP) {
        /* KEYWORD= (SELECTED_REAL_KIND's P= and R=) */
        if (n < 8) kw[n][0] = 0;
        if (lx_t == T_NAME && lx_rp < lx_rpe && *lx_rp == '=' && !(lx_rp + 1 < lx_rpe && lx_rp[1] == '=')) {
            if (n < 8 && strlen(lex_name) < 8) strcpy(kw[n], lex_name);
            f77_tok();
            f77_tok();
        }
        f77_cexpr();
        if (n < 8) {
            ty[n] = f77_cx_ty; iv[n] = f77_cx_i; dv[n] = f77_cx_d;
            d2[n] = f77_iscx(f77_cx_ty) ? f77_cx_d2 : 0.0;
            if (ty[n] == TY_INT) dv[n] = (double)iv[n];
        }
        n = n + 1;
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
    if (lx_t != T_RP) { f77_error("expected ) after an intrinsic's arguments"); return 1; }
    f77_tok();
    if (n > 8) { f77_error("too many arguments to an intrinsic in a constant expression"); return 1; }
    f77_cx_d2 = 0.0;
    if (f77_is_inquiry(nm)) {
        int r;
        r = f77_inquiry(nm, ty[0], &f77_cx_i, &f77_cx_d);
        if (r < 0) return 1;
        f77_cx_ty = r;
        if (r != TY_INT) f77_cx_i = 0;
        return 1;
    }
    if (strcmp(nm, "SELECTED_REAL_KIND") == 0 || strcmp(nm, "SELECTED_INT_KIND") == 0) {
        /* the kinds this compiler has: -1 when none will do (for REAL, -1
         * past the precision, -2 past the range, -3 past both); the
         * arguments by position or by keyword, P= and R= */
        int k; int p; int r; int hp; int hr; int isint;
        isint = nm[9] == 'I';
        p = 0; r = 0; hp = 0; hr = 0;
        for (k = 0; k < n; k++) {
            if (ty[k] != TY_INT) { f77_error("SELECTED_REAL_KIND and SELECTED_INT_KIND take INTEGER arguments"); return 1; }
            if ((!kw[k][0] && k == 0 && !isint) || strcmp(kw[k], "P") == 0) { if (isint || hp) goto selbad; p = iv[k]; hp = 1; }
            else if ((!kw[k][0] && ((k == 1 && !isint) || (k == 0 && isint))) || strcmp(kw[k], "R") == 0) { if (hr) goto selbad; r = iv[k]; hr = 1; }
            else goto selbad;
        }
        if (isint ? !hr : !(hp || hr)) goto selbad;
        f77_cx_ty = TY_INT;
        if (isint) f77_cx_i = r <= 9 ? 4 : -1;
        else if (p <= 6 && r <= 37) f77_cx_i = 4;
        else if (p <= 15 && r <= 307) f77_cx_i = 8;
        else f77_cx_i = (p > 15 ? -1 : 0) + (r > 307 ? -2 : 0);
        f77_cx_d = (double)f77_cx_i;
        return 1;
    selbad:
        f77_error(isint ? "SELECTED_INT_KIND takes one argument, R" : "SELECTED_REAL_KIND takes P, R or both");
        return 1;
    }
    if (strcmp(nm, "LEN") == 0) {
        if (n != 1 || ty[0] != TY_CHAR) { f77_error("LEN in a constant expression takes a CHARACTER constant"); return 1; }
        f77_cx_ty = TY_INT; f77_cx_i = iv[0]; f77_cx_d = (double)iv[0];
        return 1;
    }
    if (strcmp(nm, "SQRT") == 0) {
        /* correctly rounded by IEEE 754 on every host, so the host's
         * sqrt folds it as the target computes it; a REAL in double then
         * rounded to single is correctly rounded too (53 >= 2*24 + 2) */
        if (ty[0] != TY_FLOAT && ty[0] != TY_DOUBLE) { f77_error("SQRT in a constant expression needs a REAL or DOUBLE PRECISION argument"); return 1; }
        if (dv[0] < 0) { f77_error("SQRT of a negative constant"); return 1; }
        f77_cx_ty = ty[0];
        f77_cx_d = sqrt(dv[0]);
        f77_cx_round();
        f77_cx_i = f77_d2i(f77_cx_d);
        return 1;
    }
    if (strcmp(nm, "CEILING") == 0 || strcmp(nm, "FLOOR") == 0) {
        double t;
        if (ty[0] != TY_FLOAT && ty[0] != TY_DOUBLE) { f77_error("CEILING and FLOOR need a REAL argument"); return 1; }
        t = nm[0] == 'C' ? ceil(dv[0]) : floor(dv[0]);
        if (t > 2147483647.0 || t < -2147483648.0) { f77_error("CEILING or FLOOR out of INTEGER range"); return 1; }
        f77_cx_ty = TY_INT;
        f77_cx_i = (int)t;
        f77_cx_d = t;
        return 1;
    }
    if (strcmp(nm, "DCMPLX") == 0 || strcmp(nm, "CMPLX") == 0) {
        f77_cx_ty = nm[0] == 'D' ? TY_DCPLX : TY_CPLX;
        if (nm[0] == 'C' && n == 3) {               /* CMPLX(X, Y, KIND) */
            f77_cx_ty = f77_kind_ty(TY_CPLX, iv[2]);
            if (ty[2] != TY_INT || f77_cx_ty < 0) { f77_error("CMPLX's KIND is 4 or 8"); return 1; }
        }
        f77_cx_d = dv[0];
        f77_cx_d2 = n > 1 ? dv[1] : d2[0];
        f77_cx_round();
        f77_cx_i = f77_d2i(f77_cx_d);
        return 1;
    }
    if (strcmp(nm, "DBLE") == 0 || strcmp(nm, "REAL") == 0 || strcmp(nm, "INT") == 0 || strcmp(nm, "NINT") == 0) {
        /* of a COMPLEX the real part; REAL of a COMPLEX*16 is DOUBLE
         * PRECISION, as gfortran has it */
        rty = nm[0] == 'D' ? TY_DOUBLE : nm[0] == 'R' ? (ty[0] == TY_DCPLX ? TY_DOUBLE : TY_FLOAT) : TY_INT;
        if (n == 2 && nm[0] != 'D') {               /* REAL(X, KIND), INT(X, KIND), NINT(X, KIND) */
            rty = f77_kind_ty(rty, iv[1]);
            if (ty[1] != TY_INT || rty < 0) { f77_error("this kind is not supported"); return 1; }
        }
        f77_cx_ty = rty;
        if (rty == TY_INT) {
            double t;
            t = dv[0];
            if (nm[0] == 'N') t = t < 0 ? t - 0.5 : t + 0.5;
            f77_cx_i = (int)t;
            f77_cx_d = (double)f77_cx_i;
            return 1;
        }
        f77_cx_d = dv[0];
        f77_cx_round();
        f77_cx_i = f77_d2i(f77_cx_d);
        return 1;
    }
    if (strcmp(nm, "ABS") == 0) {
        f77_cx_ty = ty[0];
        if (f77_iscx(ty[0])) {
            /* |z| is a hypot, which no libm rounds the same everywhere */
            f77_error("ABS of a COMPLEX in a constant expression is not supported");
            return 1;
        } else {
            f77_cx_d = dv[0] < 0 ? -dv[0] : dv[0];
            f77_cx_i = iv[0] < 0 ? -iv[0] : iv[0];
            if (ty[0] == TY_INT) return 1;
        }
        f77_cx_round();
        f77_cx_i = f77_d2i(f77_cx_d);
        return 1;
    }
    /* MAX MIN MOD: one type for all the arguments */
    rty = ty[0];
    for (k = 1; k < n; k++) rty = f77_cx_promote(rty, ty[k]);
    if (f77_iscx(rty)) { f77_error("MAX, MIN and MOD do not take COMPLEX"); return 1; }
    f77_cx_ty = rty;
    if (strcmp(nm, "MOD") == 0) {
        if (n != 2) { f77_error("MOD takes two arguments"); return 1; }
        if (rty == TY_INT) {
            if (iv[1] == 0) { f77_error("MOD by zero in a constant expression"); return 1; }
            f77_cx_i = iv[0] % iv[1];
            f77_cx_d = (double)f77_cx_i;
            return 1;
        }
        /* fmod is exact, so the host's is the target's */
        if (dv[1] == 0) { f77_error("MOD by zero in a constant expression"); return 1; }
        f77_cx_d = fmod(dv[0], dv[1]);
        f77_cx_round();
        f77_cx_i = f77_d2i(f77_cx_d);
        return 1;
    } else {
        double r;
        int ri;
        r = dv[0]; ri = iv[0];
        for (k = 1; k < n; k++) {
            if (nm[1] == 'A' ? dv[k] > r : dv[k] < r) { r = dv[k]; ri = iv[k]; }
        }
        if (rty == TY_INT) { f77_cx_i = ri; f77_cx_d = (double)ri; return 1; }
        f77_cx_d = r;
    }
    f77_cx_round();
    f77_cx_i = f77_d2i(f77_cx_d);
    return 1;
}

static void f77_cprimary(void) {
    if (lx_t == T_SCON) {
        f77_cx_ty = TY_CHAR; f77_cx_sidx = lex_sidx; f77_cx_i = lex_slen; f77_cx_d = 0.0;
        f77_tok();
        return;
    }
    if (lx_t == T_ICON) { f77_icon_fits(); f77_cx_ty = TY_INT; f77_cx_i = lex_ival; f77_cx_d = (double)lex_ival; f77_tok(); return; }
    if (lx_t == T_RCON) { f77_cx_ty = TY_FLOAT; f77_cx_d = (double)(float)lex_dval; f77_cx_i = f77_d2i(f77_cx_d); f77_tok(); return; }
    if (lx_t == T_DCON) { f77_cx_ty = TY_DOUBLE; f77_cx_d = lex_dval; f77_cx_i = f77_d2i(lex_dval); f77_tok(); return; }
    if (lx_t == T_TRUE)  { f77_cx_ty = TY_INT; f77_cx_i = 1; f77_cx_d = 1.0; f77_tok(); return; }
    if (lx_t == T_FALSE) { f77_cx_ty = TY_INT; f77_cx_i = 0; f77_cx_d = 0.0; f77_tok(); return; }
    if (lx_t == T_LP) {
        f77_tok();
        f77_cexpr();
        if (lx_t == T_COMMA) {
            double re;
            int rty;
            rty = f77_cx_ty;
            re = f77_cx_part(f77_cx_d, rty);
            f77_tok();
            f77_cexpr();
            if (lx_t != T_RP) { f77_error("expected ) after complex constant"); return; }
            f77_tok();
            f77_cx_d2 = f77_cx_part(f77_cx_d, f77_cx_ty);
            f77_cx_ty = (rty == TY_DOUBLE || f77_cx_ty == TY_DOUBLE) ? TY_DCPLX : TY_CPLX;
            f77_cx_d = re;
            f77_cx_i = f77_d2i(re);
            return;
        }
        if (lx_t != T_RP) { f77_error("expected ) in constant expression"); return; }
        f77_tok();
        return;
    }
    if (lx_t == T_MINUS) {
        f77_tok();
        f77_cpower();                    /* -2**2 is -(2**2) */
        f77_cx_i = 0 - f77_cx_i;
        f77_cx_d = 0.0 - f77_cx_d;
        /* and a complex value's imaginary part: -(1.0,2.0) was (-1,2) */
        if (f77_iscx(f77_cx_ty)) f77_cx_d2 = 0.0 - f77_cx_d2;
        return;
    }
    if (lx_t == T_PLUS) { f77_tok(); f77_cpower(); return; }
    if (lx_t == T_NAME && lx_rp < lx_rpe && *lx_rp == '(' && f77_cintrinsic()) return;
    if (lx_t == T_NAME) {
        int s;
        int b;
        for (b = f77_cxb_n - 1; b >= 0; b--) {
            if (strcmp(f77_cxb_name[b], lex_name) == 0) {
                f77_cx_ty = TY_INT; f77_cx_i = f77_cxb_val[b]; f77_cx_d = (double)f77_cx_i;
                f77_tok();
                return;
            }
        }
        if (f77_scan_mode) {
            /* the unit scan: its table of INTEGER named constants */
            int v;
            if (!f77_scan_const(lex_name, &v)) f77_scan_bad = 1;
            f77_cx_ty = TY_INT; f77_cx_i = v; f77_cx_d = (double)v;
            f77_tok();
            return;
        }
        if (lx_rp < lx_rpe && *lx_rp == '(' && f77_csym_find(lex_name) < 0) {
            /* a function f77_cintrinsic does not evaluate: said by name,
             * its arguments passed over, so nothing after is said too */
            char m[F77_MAX_NAME + 80];
            int depth;
            if (f77_intrinsic(lex_name) != IN_NONE)
                sprintf(m, "%s in a constant expression is not supported (Fortran 2003)", lex_name);
            else sprintf(m, "%s is not a function a constant expression may use", lex_name);
            f77_error(m);
            f77_tok();
            depth = 0;
            for (;;) {
                if (lx_t == T_EOF) break;
                if (lx_t == T_LP) depth = depth + 1;
                if (lx_t == T_RP) { depth = depth - 1; if (depth == 0) { f77_tok(); break; } }
                f77_tok();
            }
            f77_cx_ty = TY_INT; f77_cx_i = 1; f77_cx_d = 1.0;
            return;
        }
        s = f77_td_in ? f77_csym_find(lex_name) : f77_sym(lex_name);
        if (s < 0) {
            f77_error("only PARAMETER constants may appear in a constant expression");
            f77_cx_ty = TY_INT; f77_cx_i = 1; f77_cx_d = 1.0;
            f77_tok();
            return;
        }
        if (f77_sparr[s]) {
            /* an element of a PARAMETER array, by constant subscripts */
            int elem; int stride; int d;
            f77_tok();
            if (lx_t != T_LP) { f77_error("a PARAMETER array where a scalar constant is wanted"); f77_cx_ty = TY_INT; f77_cx_i = 1; f77_cx_d = 1.0; return; }
            if (f77_sty[s] == TY_DERIVED) f77_error("a structure PARAMETER in a constant expression is not supported");
            else if (f77_sparr_at[s] < 0) { f77_error("an element of a module's PARAMETER array in a constant expression is not supported"); }
            f77_tok();
            elem = 0; stride = 1;
            for (d = 0; d < f77_srank[s]; d++) {
                f77_cexpr();
                if (f77_cx_ty != TY_INT || f77_cx_i < f77_slo[s][d] || f77_cx_i >= f77_slo[s][d] + f77_sext[s][d]) {
                    f77_error("a PARAMETER array's subscript is an INTEGER constant within its bounds");
                    f77_cx_i = f77_slo[s][d];
                }
                elem = elem + (f77_cx_i - f77_slo[s][d]) * stride;
                stride = stride * f77_sext[s][d];
                if (d + 1 < f77_srank[s]) { if (lx_t != T_COMMA) { f77_error("expected , in a subscript"); break; } f77_tok(); }
            }
            if (lx_t != T_RP) f77_error("expected ) after a subscript"); else f77_tok();
            if (f77_sparr_at[s] >= 0) f77_cx_load(&f77_cxp[f77_sparr_at[s] + elem]);
            else { f77_cx_ty = TY_INT; f77_cx_i = 1; f77_cx_d = 1.0; }
            return;
        }
        if (f77_sparam[s] && f77_sty[s] == TY_CHAR) {
            f77_cx_ty = TY_CHAR; f77_cx_sidx = f77_spstr[s]; f77_cx_i = f77_slen[s]; f77_cx_d = 0.0;
            if (f77_cx_sidx < 0 || f77_cx_i < 0) {
                /* one whose value was refused (said there): no string */
                f77_cx_sidx = f77_intern_str("", 0); f77_cx_i = 0;
            }
            f77_tok();
            return;
        }
        if (!f77_sparam[s]) {
            f77_error("only PARAMETER constants may appear in a constant expression");
            f77_cx_ty = TY_INT; f77_cx_i = 1; f77_cx_d = 1.0;
            f77_tok();
            return;
        }
        f77_cx_ty = f77_sty[s];
        f77_cx_i = f77_spival[s];
        f77_cx_d = f77_spdval[s];
        f77_tok();
        return;
    }
    f77_error("bad constant expression");
    f77_cx_ty = TY_INT; f77_cx_i = 1; f77_cx_d = 1.0;
}

/* fort370: ** in a constant expression, right-associative; F77 (6.1.2,
 * 7.1.2) lets a constant expression raise to an INTEGER power only, so
 * it is repeated multiplication.  It was refused: PARAMETER (N =
 * 2**10) said "expected ) after PARAMETER list". */
static void f77_cpower(void) {
    int bty;
    int bi;
    double bd;
    double bd2;
    int n;
    int k;
    f77_cprimary();
    if (lx_t != T_POWER) return;
    bty = f77_cx_ty; bi = f77_cx_i; bd = f77_cx_d; bd2 = f77_iscx(bty) ? f77_cx_d2 : 0.0;
    f77_tok();
    f77_cpower();
    if (f77_cx_ty != TY_INT) {
        f77_error("a constant expression raises to an INTEGER power only");
        f77_cx_ty = bty; f77_cx_i = bi; f77_cx_d = bd; f77_cx_d2 = bd2;
        return;
    }
    n = f77_cx_i;
    f77_cx_ty = bty;
    if (bty == TY_INT) {
        int r;
        if (n < 0) {
            if (bi == 0) { f77_error("zero to a negative power in constant expression"); r = 0; }
            else r = (bi == 1) ? 1 : (bi == -1) ? ((-n) % 2 ? -1 : 1) : 0;
        } else {
            r = 1;
            for (k = 0; k < n; k++) r = r * bi;
        }
        f77_cx_i = r;
        f77_cx_d = (double)r;
    } else if (f77_iscx(bty)) {
        double rr; double ri; double t;
        rr = 1.0; ri = 0.0;
        for (k = 0; k < (n < 0 ? -n : n); k++) { t = rr * bd - ri * bd2; ri = rr * bd2 + ri * bd; rr = t; }
        if (n < 0) {
            double den;
            den = rr * rr + ri * ri;
            if (den == 0.0) { f77_error("zero to a negative power in constant expression"); den = 1.0; }
            rr = rr / den; ri = 0.0 - ri / den;
        }
        f77_cx_d = rr; f77_cx_d2 = ri; f77_cx_i = (int)rr;
        f77_cx_round();
    } else {
        double r;
        r = 1.0;
        for (k = 0; k < (n < 0 ? -n : n); k++) r = r * bd;
        if (n < 0) {
            if (r == 0.0) { f77_error("zero to a negative power in constant expression"); r = 1.0; }
            r = 1.0 / r;
        }
        f77_cx_d = r;
        f77_cx_round();
        f77_cx_i = f77_d2i(f77_cx_d);
    }
}

static int f77_cx_promote(int a, int b) {
    if (a == TY_DCPLX || b == TY_DCPLX ||
        (a == TY_CPLX && b == TY_DOUBLE) || (a == TY_DOUBLE && b == TY_CPLX)) return TY_DCPLX;
    if (a == TY_CPLX || b == TY_CPLX) return TY_CPLX;
    if (a == TY_DOUBLE || b == TY_DOUBLE) return TY_DOUBLE;
    if (a == TY_FLOAT || b == TY_FLOAT) return TY_FLOAT;
    return TY_INT;
}

static void f77_cterm(void) {
    int ty; int iv; double dv; int mul; double d2v;
    f77_cpower();
    for (;;) {
        if (lx_t == T_STAR) mul = 1;
        else if (lx_t == T_SLASH && !(lx_rp < lx_rpe && *lx_rp == ')')) mul = 0;   /* / ) closes a constructor */
        else return;
        ty = f77_cx_ty; iv = f77_cx_i; dv = f77_cx_d;
        d2v = f77_iscx(ty) ? f77_cx_d2 : 0.0;
        f77_tok();
        f77_cpower();
        if (f77_iscx(ty) || f77_iscx(f77_cx_ty)) {
            /* fort370: both parts (fort370 issue 11); the evaluator
             * took the real parts alone, and (1,2)*(3,4) came out (3,4) */
            double br; double bi; double re; double im;
            br = f77_cx_d;
            bi = f77_iscx(f77_cx_ty) ? f77_cx_d2 : 0.0;
            f77_cx_ty = f77_cx_promote(ty, f77_cx_ty);
            if (mul) {
                re = dv * br - d2v * bi;
                im = dv * bi + d2v * br;
            } else {
                double den;
                den = br * br + bi * bi;
                if (den == 0.0) { f77_error("division by zero in constant expression"); den = 1.0; }
                re = (dv * br + d2v * bi) / den;
                im = (d2v * br - dv * bi) / den;
            }
            f77_cx_d = re;
            f77_cx_d2 = im;
            f77_cx_round();
            f77_cx_i = f77_d2i(f77_cx_d);
            continue;
        }
        f77_cx_ty = f77_cx_promote(ty, f77_cx_ty);
        if (mul) {
            f77_cx_i = iv * f77_cx_i;
            f77_cx_d = dv * f77_cx_d;
        } else if (f77_cx_ty == TY_INT) {
            if (f77_cx_i == 0) { f77_error("division by zero in constant expression"); f77_cx_i = 1; }
            /* -2**31 / -1 overflows a C int; fold it as DIV does (SPEC 4.1) */
            f77_cx_i = f77_cx_i == -1 ? (int)(0u - (unsigned int)iv) : iv / f77_cx_i;
        } else {
            if (f77_cx_d == 0.0) { f77_error("division by zero in constant expression"); f77_cx_d = 1.0; }
            f77_cx_d = dv / f77_cx_d;
        }
        f77_cx_round();
        if (f77_cx_ty == TY_INT) f77_cx_d = (double)f77_cx_i;
        else f77_cx_i = f77_d2i(f77_cx_d);
    }
}

static void f77_carith(void) {
    int ty; int iv; double dv; int add; double d2v;
    f77_cterm();
    for (;;) {
        if (lx_t == T_PLUS) add = 1;
        else if (lx_t == T_MINUS) add = 0;
        else return;
        ty = f77_cx_ty; iv = f77_cx_i; dv = f77_cx_d;
        d2v = f77_iscx(ty) ? f77_cx_d2 : 0.0;
        f77_tok();
        f77_cterm();
        if (f77_iscx(ty) || f77_iscx(f77_cx_ty)) {
            double bi;
            bi = f77_iscx(f77_cx_ty) ? f77_cx_d2 : 0.0;
            f77_cx_ty = f77_cx_promote(ty, f77_cx_ty);
            f77_cx_d = add ? dv + f77_cx_d : dv - f77_cx_d;
            f77_cx_d2 = add ? d2v + bi : d2v - bi;
            f77_cx_round();
            f77_cx_i = f77_d2i(f77_cx_d);
            continue;
        }
        f77_cx_ty = f77_cx_promote(ty, f77_cx_ty);
        if (add) { f77_cx_i = iv + f77_cx_i; f77_cx_d = dv + f77_cx_d; }
        else     { f77_cx_i = iv - f77_cx_i; f77_cx_d = dv - f77_cx_d; }
        f77_cx_round();
        if (f77_cx_ty == TY_INT) f77_cx_d = (double)f77_cx_i;
        else f77_cx_i = f77_d2i(f77_cx_d);
    }
}

/* The logical constant expression (F77 6.7.2.2): a relation between two
 * arithmetic ones, then .NOT., .AND., .OR., .EQV. and .NEQV. in their
 * order.  A truth value is the INTEGER 0 or 1, as .TRUE. and .FALSE.
 * are here. */
static void f77_cx_truth(int v) { f77_cx_ty = TY_INT; f77_cx_i = v != 0; f77_cx_d = (double)f77_cx_i; }
/* a // b of CHARACTER constants (F77 6.7: a character constant
 * expression may concatenate) */
static void f77_cconcat(void) {
    char buf[F77_MAX_STMT];
    int n; int sidx; int len;
    f77_carith();
    while (lx_t == T_CONCAT) {
        if (f77_cx_ty != TY_CHAR) { f77_error("// joins CHARACTER values"); f77_tok(); f77_carith(); continue; }
        sidx = f77_cx_sidx; len = f77_cx_i;
        f77_tok();
        f77_carith();
        if (f77_cx_ty != TY_CHAR) { f77_error("// joins CHARACTER values"); continue; }
        if (len + f77_cx_i >= F77_MAX_STMT) { f77_error("a CHARACTER constant expression too long"); continue; }
        n = 0;
        memcpy(buf, lex_strpool + lex_str_off[sidx], len); n = len;
        memcpy(buf + n, lex_strpool + lex_str_off[f77_cx_sidx], f77_cx_i); n = n + f77_cx_i;
        f77_cx_sidx = f77_intern_str(buf, n);
        f77_cx_i = n;
        f77_cx_d = 0.0;
    }
}
static void f77_crel(void) {
    int op; int ty; int iv; double dv; int r;
    f77_cconcat();
    if (!(lx_t == T_EQ || lx_t == T_NE || lx_t == T_LT || lx_t == T_LE || lx_t == T_GT || lx_t == T_GE)) return;
    op = lx_t; ty = f77_cx_ty; iv = f77_cx_i; dv = f77_cx_d;
    f77_tok();
    f77_cconcat();
    if (ty == TY_CHAR || f77_cx_ty == TY_CHAR || f77_iscx(ty) || f77_iscx(f77_cx_ty)) {
        f77_error("a CHARACTER or COMPLEX comparison in a constant expression is not supported");
        f77_cx_truth(0);
        return;
    }
    if (ty == TY_INT && f77_cx_ty == TY_INT) { dv = (double)iv; f77_cx_d = (double)f77_cx_i; }
    r = op == T_EQ ? dv == f77_cx_d : op == T_NE ? dv != f77_cx_d : op == T_LT ? dv < f77_cx_d :
        op == T_LE ? dv <= f77_cx_d : op == T_GT ? dv > f77_cx_d : dv >= f77_cx_d;
    f77_cx_truth(r);
}
static void f77_cnot(void) {
    if (lx_t != T_NOT) { f77_crel(); return; }
    f77_tok();
    f77_cnot();
    f77_cx_truth(!f77_cx_i);
}
static void f77_cand(void) {
    int a;
    f77_cnot();
    while (lx_t == T_AND) { a = f77_cx_i; f77_tok(); f77_cnot(); f77_cx_truth(a && f77_cx_i); }
}
static void f77_cor(void) {
    int a;
    f77_cand();
    while (lx_t == T_OR) { a = f77_cx_i; f77_tok(); f77_cand(); f77_cx_truth(a || f77_cx_i); }
}
static void f77_cexpr(void) {
    int a; int op;
    f77_cor();
    while (lx_t == T_EQV || lx_t == T_NEQV) {
        a = f77_cx_i; op = lx_t;
        f77_tok();
        f77_cor();
        f77_cx_truth(op == T_EQV ? !a == !f77_cx_i : !a != !f77_cx_i);
    }
}

/* One dimension bound: `*` (assumed size), a non-PARAMETER name (an
 * adjustable dimension), or a constant expression -- which is where a
 * PARAMETER bound like A(N) or A(2*N+1) resolves. */
/* One dimension bound.  A constant expression gives its value; `*` is
 * an assumed size; an expression naming anything that is not a
 * PARAMETER (a dummy, say: A(LDA, 2*N+1)) is an adjustable bound,
 * evaluated here in the declaration part -- the entry block, which
 * dominates every subscript -- and returned through *val. */
static int f77_bound_star;      /* set by f77_bound on a `*` */
static int f77_bound(int *val) {
    int i;
    int depth;
    int runtime;
    *val = -1;
    if (lx_t == T_STAR) { f77_tok(); f77_bound_star = 1; return 1; }   /* assumed size */
    runtime = 0;
    i = (int)(lx_rts - lx_stmt);
    depth = 0;
    while (i < lx_stmt_len) {
        int c;
        c = lx_stmt[i];
        if (c == '(') depth = depth + 1;
        else if (c == ')') { if (depth == 0) break; depth = depth - 1; }
        else if ((c == ',' || c == ':') && depth == 0) break;
        if (lx_isalpha(c)) {
            char nm[F77_MAX_NAME];
            int j;
            int sf;
            j = i;
            while (j < lx_stmt_len && (lx_isalpha(lx_stmt[j]) || lx_isdigit(lx_stmt[j]))) j = j + 1;
            if (j - i < F77_MAX_NAME) {
                memcpy(nm, lx_stmt + i, j - i);
                nm[j - i] = 0;
                sf = f77_csym_find(nm);
                if (sf < 0 || !f77_sparam[sf]) runtime = 1;
            }
            i = j;
            continue;
        }
        i = i + 1;
    }
    if (f77_td_in) runtime = 0;          /* a component's bounds are constant expressions */
    if (runtime) {
        int v;
        v = f77_expr();
        *val = f77_cvt(v, &ex_hi, ex_ty, TY_INT);
        return 1;
    }
    f77_cexpr();
    if (f77_cx_ty != TY_INT) { f77_error("dimension bound must be an integer constant"); return 1; }
    return f77_cx_i;
}

/* Parse `(d1[,d2...])` after a name, each dimension `[lo:]hi`. */
/* Is the array spec at lx_t's '(' an assumed shape -- every item [lo]:
 * with nothing after its colon? */
static int f77_spec_is_assumed(void) {
    int i; int d; int colon; int any;
    i = (int)(lx_rts - lx_stmt);
    if (i >= lx_stmt_len || lx_stmt[i] != '(') return 0;
    d = 0; colon = 0; any = 0;
    for (; i < lx_stmt_len; i++) {
        int c;
        c = lx_stmt[i];
        if (c == '(') { d = d + 1; if (d == 1) continue; }
        if (c == ')') { d = d - 1; if (d == 0) return any && colon; }
        if (d != 1) continue;
        if (c == ':') { colon = 1; any = 1; if (lx_stmt[i + 1] != ',' && lx_stmt[i + 1] != ')') return 0; }
        else if (c == ',') { if (!colon) return 0; colon = 0; }
    }
    return 0;
}

/* An assumed shape, (:), (0:,:) ..., lx_t at the '(': a dummy's, whose
 * bounds come from its actual (f77_sashape).  The lower bounds are
 * constants. */
static void f77_parse_assumed(int s) {
    int rank;
    rank = 0;
    f77_tok();
    for (;;) {
        int lo;
        lo = 1;
        if (lx_t != T_COLON) {
            f77_cexpr();
            if (f77_cx_ty != TY_INT) { f77_error("an assumed-shape array's lower bound is supported only as an INTEGER constant"); return; }
            lo = f77_cx_i;
        }
        if (lx_t != T_COLON) { f77_error("expected : in an assumed shape"); return; }
        f77_tok();
        if (rank >= F77_MAX_RANK) { f77_error("too many dimensions"); return; }
        f77_slo[s][rank] = lo;
        f77_sext[s][rank] = 1;
        f77_slov[s][rank] = -1;
        f77_sextv[s][rank] = -1;
        rank = rank + 1;
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
    if (lx_t != T_RP) { f77_error("expected ) after an assumed shape"); return; }
    f77_tok();
    if (!f77_sarg[s]) { f77_error("a shape of (:) is an assumed-shape dummy's or an ALLOCATABLE array's"); return; }
    f77_srank[s] = rank;
    f77_sashape[s] = 1;
}

static int f77_len_auto(int s);
static void f77_parse_dims(int s) {
    int rank;
    int lo;
    int hi;
    int losym;
    int hisym;
    if (f77_srank[s] > 0 && f77_inline_depth == 0 && s != f77_result_sym && !f77_td_in) {
        char m[F77_MAX_NAME + 40];
        sprintf(m, "%s already has its dimensions", f77_sname[s]);
        f77_error(m);
    }
    if (f77_spec_is_assumed()) { f77_parse_assumed(s); return; }
    rank = 0;
    f77_tok();                       /* past ( */
    f77_bound_star = 0;
    for (;;) {
        lo = 1;
        losym = -1;
        hi = f77_bound(&hisym);
        if (lx_t == T_COLON) {
            f77_tok();
            lo = hi;
            losym = hisym;
            hi = f77_bound(&hisym);
        }
        if (rank < F77_MAX_RANK) {
            f77_slo[s][rank] = (losym >= 0) ? 0 : lo;
            f77_slov[s][rank] = losym;
            if (hisym >= 0 || losym >= 0) {
                /* extent = hi - lo + 1 at run time */
                int hv; int lv; int e;
                hv = (hisym >= 0) ? hisym : f77_iconst(hi);
                lv = (losym >= 0) ? losym : f77_iconst(lo);
                e = hi_emit(HI_SUB, TY_INT, hv, lv, 0, NULL);
                f77_sextv[s][rank] = hi_emit(HI_ADDI, TY_INT, e, -1, 1, NULL);
                f77_sext[s][rank] = 1;      /* size unknown until run time */
            } else {
                f77_sextv[s][rank] = -1;
                f77_sext[s][rank] = hi - lo + 1;
                if (f77_sext[s][rank] < 0) f77_sext[s][rank] = 0;
            }
        }
        rank = rank + 1;
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
    if (lx_t != T_RP) f77_error("expected ) after dimensions");
    else f77_tok();
    if (rank > F77_MAX_RANK) { f77_error("too many dimensions"); rank = F77_MAX_RANK; }
    f77_srank[s] = rank;
    f77_sassz[s] = f77_bound_star;
    f77_sauto[s] = !f77_sarg[s] && !f77_salloc[s] && (f77_adjustable(s) || f77_len_auto(s));
    /* A splice has no place to allocate one, and the scan keeps a unit
     * that has one from being spliced (f77_scan_may_auto).  Where the
     * scan misses, say so: the array had room for one element a
     * dimension, on the caller's stack, and its address was handed to
     * free() at RETURN -- INTEGER, DIMENSION(N,9) :: A, which the scan
     * did not see for an array (found 2026-11-11 by the interpreter's
     * memcheck: the free of a stack address, in a program whose answers
     * were right). */
    if (f77_sauto[s] && f77_inline_depth > 0) f77_error("an automatic array in a spliced unit (an f77 defect)");
}

#define F77_LEN_RT (-4)
static int f77_clen_rtv;
/* A declared length: a constant, -1 for (*), or F77_LEN_RT -- a dummy's
 * length as it declares it (its hidden length is passed and not read),
 * or an automatic object's, allocated at entry by that length. */
static int f77_len_auto(int s) {
    return f77_slenx[s] && !f77_sarg[s];
}
static void f77_set_clen(int s, int clen) {
    if (clen != F77_LEN_RT) { f77_slen[s] = clen; return; }
    if (s == f77_result_sym || (f77_ukind[f77_cur_unit] == F77_UNIT_FUNC && strcmp(f77_sname[s], f77_unit_rname(f77_cur_unit)) == 0)) {
        f77_error("a function result whose length is not a constant is not supported");
        return;
    }
    if (f77_ukind[f77_cur_unit] == F77_UNIT_PROGRAM || f77_ukind[f77_cur_unit] == F77_UNIT_MODULE || f77_ukind[f77_cur_unit] == F77_UNIT_BDATA) {
        f77_error("a CHARACTER length that is not a constant is only for a subprogram's dummies and variables");
        return;
    }
    f77_slen[s] = -1;
    f77_slenv[s] = f77_clen_rtv;
    f77_slenx[s] = 1;
    if (!f77_sarg[s]) f77_sauto[s] = 1;
}

/* A CHARACTER length after the `*`: n, (cexpr), or (*) for an
 * assumed-length dummy (returned as -1). */
static void f77_cexpr(void);
/* fort370: a numeric type's length after the `*` (the current token),
 * read as digits from the text and the scan resumed after them -- the
 * scanner would take REAL*8E1 as the constant 8E1.  Returns 1 with *n,
 * or 0 (no digits; the scan moved past the star). */
static int f77_star_len(int *n) {
    int off;
    int k;
    int v;
    off = (int)(lx_rte - lx_stmt);
    k = 0;
    v = 0;
    while (off + k < lx_stmt_len && lx_isdigit(lx_stmt[off + k])) { v = v * 10 + (lx_stmt[off + k] - '0'); k = k + 1; }
    if (k == 0) { f77_tok(); return 0; }
    *n = v;
    f77_scan_from(off + k);
    return 1;
}

/* A CHARACTER length that is a specification expression (F90 7.1.6.2)
 * and not a constant -- CHARACTER(LEN=N) with N a dummy or in COMMON --
 * is F77_LEN_RT, its value (never below 0) in f77_clen_rtv: a dummy's
 * declared length, or an automatic object's (f77_set_clen).  A name
 * that is a variable or an array says so; one before a '(' that is not
 * a symbol is an intrinsic, which a constant expression may hold. */
static int f77_len_runtime(void) {
    int i; int depth;
    if (f77_scan_mode || f77_td_in) return 0;
    i = (int)(lx_rts - lx_stmt);
    depth = 0;
    while (i < lx_stmt_len) {
        int c;
        c = lx_stmt[i];
        if (c == '\'' || c == '"') return 0;
        if (c == '(') depth = depth + 1;
        else if (c == ')') { if (depth == 0) break; depth = depth - 1; }
        else if (c == ',' && depth == 0) break;
        if (lx_isalpha(c)) {
            char nm[F77_MAX_NAME];
            int j; int sf;
            j = i;
            while (j < lx_stmt_len && (lx_isalpha(lx_stmt[j]) || lx_isdigit(lx_stmt[j]) || lx_stmt[j] == '_')) j = j + 1;
            if (j - i < F77_MAX_NAME) {
                memcpy(nm, lx_stmt + i, j - i);
                nm[j - i] = 0;
                sf = f77_csym_find(nm);
                if (sf >= 0 ? !f77_sparam[sf] : (j >= lx_stmt_len || lx_stmt[j] != '(')) return 1;
            }
            i = j;
            continue;
        }
        i = i + 1;
    }
    return 0;
}
static int f77_len_rt_parse(void) {
    int v;
    v = f77_expr();
    v = f77_cvt(v, &ex_hi, ex_ty, TY_INT);
    f77_clen_rtv = f77_select(hi_emit(HI_SLT, TY_INT, v, f77_iconst(0), 0, NULL), f77_iconst(0), v);
    return F77_LEN_RT;
}

static int f77_char_len(void) {
    int n;
    if (lx_t == T_ICON) { n = lex_ival; f77_tok(); return n; }
    if (lx_t == T_RCON || lx_t == T_DCON) {
        /* CHARACTER*2D2XVK: the scanner read 2D2 as a constant.  The
         * digits are the length; the scanner restarts after them. */
        int off;
        off = (int)(lx_rts - lx_stmt);
        n = 0;
        while (off < lx_stmt_len && lx_isdigit(lx_stmt[off])) {
            n = n * 10 + (lx_stmt[off] - '0');
            off = off + 1;
        }
        f77_scan_from(off);
        return n;
    }
    if (lx_t != T_LP) { f77_error("bad CHARACTER length"); return 1; }
    f77_tok();
    if (lx_t == T_STAR) {
        f77_tok();
        if (lx_t != T_RP) { f77_error("expected ) after CHARACTER*(*"); return 1; }
        f77_tok();
        return -1;
    }
    if (f77_len_runtime()) {
        n = f77_len_rt_parse();
        if (lx_t != T_RP) { f77_error("expected ) after CHARACTER length"); return 1; }
        f77_tok();
        return n;
    }
    f77_clen_a = (int)(lx_rts - lx_stmt);
    f77_cexpr();
    f77_clen_b = (int)(lx_rts - lx_stmt);
    if (lx_t != T_RP) { f77_error("expected ) after CHARACTER length"); return 1; }
    f77_tok();
    if (f77_cx_ty != TY_INT || f77_cx_i < 0) { f77_error("CHARACTER length must be an integer constant"); return 1; }
    return f77_cx_i;
}

/* A CHARACTER selector (Fortran 90), lx_t at its '(': (n), (LEN=n),
 * (n, KIND=k), (LEN=n, KIND=k), (KIND=k [, LEN=n]) -- n a constant
 * expression or *, and one kind here, 1.  The length; -1 for *. */
static int f77_char_sel(void) {
    int len; int got_len; int got_kind; int pos;
    len = 1; got_len = 0; got_kind = 0; pos = 0;
    f77_tok();
    for (;;) {
        int is_kind;
        is_kind = pos == 1;
        if (lx_t == T_NAME && lx_rp < lx_rpe && *lx_rp == '=' && !(lx_rp + 1 < lx_rpe && lx_rp[1] == '=') &&
            (strcmp(lex_name, "LEN") == 0 || strcmp(lex_name, "KIND") == 0)) {
            is_kind = lex_name[0] == 'K';
            f77_tok(); f77_tok();
        }
        if (is_kind) {
            int k;
            if (got_kind || !f77_const_int(&k)) { f77_error("a CHARACTER's kind is one INTEGER constant"); return 1; }
            if (k != 1) {
                char m[64];
                sprintf(m, "CHARACTER kind %d is not supported", k);
                f77_error(m);
                return 1;
            }
            got_kind = 1;
        } else {
            if (got_len) { f77_error("a CHARACTER's length is given once"); return 1; }
            if (lx_t == T_STAR) { f77_tok(); len = -1; }
            else if (f77_len_runtime()) len = f77_len_rt_parse();
            else {
                f77_clen_a = (int)(lx_rts - lx_stmt);
                f77_cexpr();
                f77_clen_b = (int)(lx_rts - lx_stmt);
                if (f77_cx_ty != TY_INT || f77_cx_i < 0) { f77_error("CHARACTER length must be an integer constant"); return 1; }
                len = f77_cx_i;
            }
            got_len = 1;
        }
        pos = pos + 1;
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
    if (lx_t != T_RP) { f77_error("expected ) after CHARACTER length"); return 1; }
    f77_tok();
    return len;
}

/* A deferred shape, (:) or (:,:,...), lx_t at the '(': the rank of an
 * ALLOCATABLE array, its bounds left to ALLOCATE.  1, or 0 on error. */
static int f77_parse_deferred(int s) {
    int rank;
    int k;
    rank = 0;
    f77_tok();
    for (;;) {
        if (lx_t != T_COLON) { f77_error("an ALLOCATABLE or POINTER array's shape is (:), (:,:) ..., its bounds given by ALLOCATE or =>"); return 0; }
        f77_tok();
        if (rank >= F77_MAX_RANK) { f77_error("too many dimensions"); return 0; }
        rank = rank + 1;
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
    if (lx_t != T_RP) { f77_error("expected ) after a deferred shape"); return 0; }
    f77_tok();
    f77_srank[s] = rank;
    for (k = 0; k < rank; k++) {
        f77_slo[s][k] = 1;
        f77_sext[s][k] = 1;
        f77_slov[s][k] = -1;
        f77_sextv[s][k] = -1;
        f77_sextsym[s][k] = -1;
    }
    f77_sassz[s] = 0;
    f77_salloc[s] = 1;
    return 1;
}

/* Type declarations, and DIMENSION (which sets shape without a type).
 * Fortran 90's form too: type [, attribute]... :: entity [= value], ...
 * with CHARACTER(LEN=n) or CHARACTER(n) for the length. */
static int f77_decl_init(int s);
static int f77_decl_init_eq(int s);
static int f77_decl_null(int s);
static int f77_null_here(void);
static int f77_param_def(int s);
static int f77_save_note(int s);
static int f77_decl_dt;          /* TYPE(name): its type */
static void f77_stmt_decl(int ty, int skip) {
    int s;
    int clen;
    int tnar;
    int dcolon;
    int has_dc;
    int a_param;
    int a_save;
    int a_ext;
    int a_intr;
    int a_alloc;
    int a_out;                    /* INTENT(OUT) */
    int a_vis;              /* PUBLIC 1, PRIVATE 2 */
    int a_opt;
    int a_ptr;
    int a_tgt;
    int dim_off;
    clen = 1;
    a_alloc = 0;
    a_out = 0;
    a_vis = 0;
    a_opt = 0;
    a_ptr = 0;
    a_tgt = 0;
    tnar = 0;
    dcolon = 0;
    a_param = 0; a_save = 0; a_ext = 0; a_intr = 0;
    dim_off = -1;
    /* A spliced callee's declarations are read again inside its
     * caller's body; only the unit's own text is held to the order. */
    if (!f77_decls_open && f77_inline_depth == 0) {
        f77_error(ty < 0 ? "DIMENSION after the first executable statement"
                         : "a type statement after the first executable statement");
        return;
    }
    {
        int c;
        c = f77_toplevel(':', 0);
        has_dc = c >= 0 && c + 1 < lx_stmt_len && lx_stmt[c + 1] == ':';
    }
    f77_scan_from(skip);
    /* Type-level length: REAL*8 X, CHARACTER*10 S.  Per-name forms
     * (REAL X*8, CHARACTER S*10) are below. */
    if (lx_t == T_STAR) {
        int n;
        if (ty == TY_CHAR) {
            f77_tok();
            clen = f77_char_len();
        } else if (f77_star_len(&n)) {
            ty = f77_lenty(ty, n, f77_decl_log, 1);
            tnar = f77_lennar(ty, n, f77_decl_log);
        }
        if (lx_t == T_COMMA && !has_dc) f77_tok();       /* CHARACTER*10, A, B */
    } else if (lx_t == T_LP && ty == TY_CHAR) {
        /* CHARACTER(LEN=n), CHARACTER(n), CHARACTER(LEN=*), a KIND with it */
        clen = f77_char_sel();
    } else if (lx_t == T_LP && ty == TY_DERIVED) {
        /* TYPE(name) (Fortran 90) */
        f77_tok();
        if (lx_t == T_NAME && f77_td_in && strcmp(lex_name, f77_td_name) == 0) f77_decl_dt = f77_ndt;  /* the type being defined: a POINTER to it */
        else if (lx_t != T_NAME || (f77_decl_dt = f77_dt_find(lex_name)) < 0) {
            char m[F77_MAX_NAME + 40];
            sprintf(m, "no derived type %s here", lx_t == T_NAME ? lex_name : "");
            f77_error(m);
            return;
        }
        f77_tok();
        if (lx_t != T_RP) { f77_error("expected ) after TYPE(name"); return; }
        f77_tok();
        if (lx_t == T_COMMA && !has_dc) f77_tok();
    } else if (lx_t == T_LP && ty >= 0) {
        /* a kind: REAL(WP), REAL(KIND=8), COMPLEX(DP) (Fortran 90) */
        ty = f77_kind_sel(ty);
        if (ty < 0) return;
    }
    if (has_dc) {
        /* [, attribute]... :: */
        while (lx_t == T_COMMA) {
            char at[F77_MAX_NAME];
            f77_tok();
            if (lx_t != T_NAME) { f77_error("expected an attribute"); return; }
            strcpy(at, lex_name);
            f77_tok();
            if (f77_td_in && strcmp(at, "DIMENSION") != 0 && strcmp(at, "POINTER") != 0 && strcmp(at, "ALLOCATABLE") != 0) {
                char m[F77_MAX_NAME + 80];
                sprintf(m, "%s is no attribute of a component: POINTER, DIMENSION or ALLOCATABLE", at);
                f77_error(m);
                return;
            }
            if (strcmp(at, "PARAMETER") == 0) a_param = 1;
            else if (strcmp(at, "SAVE") == 0) a_save = 1;
            else if (strcmp(at, "EXTERNAL") == 0) a_ext = 1;
            else if (strcmp(at, "INTRINSIC") == 0) a_intr = 1;
            else if (strcmp(at, "DIMENSION") == 0) {
                int end;
                if (lx_t != T_LP) { f77_error("DIMENSION needs (bounds)"); return; }
                dim_off = (int)(lx_rts - lx_stmt);
                end = f77_match_paren(dim_off);
                if (end < 0) { f77_error("expected ) after DIMENSION bounds"); return; }
                f77_scan_from(end);
            } else if (strcmp(at, "INTENT") == 0) {
                /* recorded nowhere yet: checking it is the caller's
                 * business, and F90 does not require a processor to */
                if (lx_t != T_LP) { f77_error("INTENT needs (IN), (OUT) or (INOUT)"); return; }
                f77_tok();
                if (lx_t != T_NAME || (strcmp(lex_name, "IN") != 0 && strcmp(lex_name, "OUT") != 0 &&
                                       strcmp(lex_name, "INOUT") != 0)) {
                    f77_error("INTENT needs (IN), (OUT) or (INOUT)");
                    return;
                }
                a_out = strcmp(lex_name, "OUT") == 0;
                f77_tok();
                if (lx_t != T_RP) { f77_error("expected ) after INTENT"); return; }
                f77_tok();
            } else if (strcmp(at, "ALLOCATABLE") == 0) {
                a_alloc = 1;
            } else if (strcmp(at, "PUBLIC") == 0 || strcmp(at, "PRIVATE") == 0) {
                a_vis = at[1] == 'R' ? 2 : 1;
            } else if (strcmp(at, "OPTIONAL") == 0) {
                a_opt = 1;
            } else if (strcmp(at, "POINTER") == 0) {
                a_ptr = 1;
            } else if (strcmp(at, "TARGET") == 0) {
                a_tgt = 1;
            } else {
                char m[F77_MAX_NAME + 96];
                sprintf(m, "%s is not an attribute", at);
                f77_error(m);
                return;
            }
        }
        if (lx_t != T_COLON) { f77_error("expected :: in a declaration"); return; }
        f77_tok();
        if (lx_t != T_COLON) { f77_error("expected :: in a declaration"); return; }
        f77_tok();
        dcolon = 1;
    }
    for (;;) {
        /* a name, and after each comma another: INTEGER alone, DIMENSION
         * alone and INTEGER I1, I2, were declarations of nothing */
        if (lx_t != T_NAME) { f77_error("a declaration needs the name it declares"); return; }
        if (a_vis) f77_vis_note(lex_name, a_vis == 2);
        s = f77_sym_decl(lex_name);
        if (a_opt) f77_opt_note(s);
        if (ty >= 0) {                  /* declaration overrides implicit typing */
            /* once (5.1: an entity's type is declared by one statement).
             * INTEGER K twice, or REAL K after it, was the last one's. */
            if (strcmp(f77_sname[s], lex_name) == 0) {      /* not an ENTRY's name for the one result */
                if (f77_sdeclared[s]) {
                    char m[F77_MAX_NAME + 40];
                    sprintf(m, "%s already has a type", lex_name);
                    f77_error(m);
                    return;
                }
                f77_sdeclared[s] = 1;
            }
            f77_sty[s] = ty;
            if (ty == TY_DERIVED) f77_sdt[s] = f77_decl_dt;
            f77_styped[s] = 1;
            f77_slog[s] = f77_decl_log;
            f77_snar[s] = tnar;
            if (ty == TY_CHAR) f77_set_clen(s, clen);
        }
        f77_tok();
        /* name*len(dims) and name(dims)*len are both F77. */
        if (lx_t == T_LP && (a_alloc || a_ptr)) { if (!f77_parse_deferred(s)) return; }
        else if (lx_t == T_LP) f77_parse_dims(s);
        if (lx_t == T_STAR) {           /* REAL*8 X -- length specifier */
            int n;
            if (f77_sty[s] == TY_CHAR) {
                f77_tok();
                f77_set_clen(s, f77_char_len());
            } else if (f77_star_len(&n)) {
                f77_sty[s] = f77_lenty(f77_sty[s], n, f77_slog[s], 1);
                f77_snar[s] = f77_lennar(f77_sty[s], n, f77_slog[s]);
            }
            if (lx_t == T_LP) f77_parse_dims(s);
        }
        if (dcolon) {
            if (f77_srank[s] == 0 && dim_off >= 0) {
                /* the DIMENSION attribute: the shape of every entity
                 * that does not give its own */
                int pos;
                pos = (int)(lx_rts - lx_stmt);
                if (lx_t == T_EOF) pos = lx_stmt_len;
                f77_scan_from(dim_off);
                if (a_alloc || a_ptr) { if (!f77_parse_deferred(s)) return; }
                else f77_parse_dims(s);
                f77_scan_from(pos);
            }
            if (a_ptr && !f77_ptr_note(s)) return;
            if (a_tgt) f77_starg[s] = 1;
            if (a_out) f77_sintout[s] = 1;
            if (a_alloc) {
                if (!f77_salloc[s]) { f77_error("an ALLOCATABLE array needs its rank, as (:) or (:,:)"); return; }
                if (f77_sarg[s]) { f77_error("an ALLOCATABLE dummy argument is not supported"); return; }
                if (a_param || lx_t == T_ASSIGN) { f77_error("an ALLOCATABLE array cannot have a value in its declaration"); return; }
            }
            if (a_ext) f77_sexternal[s] = 1;
            if (a_intr) f77_sintrinsic[s] = 1;
            if (a_save && !f77_save_note(s)) return;
        }
        f77_realloc_sym(s);
        if (ty >= 0 && f77_ukind[f77_cur_unit] == F77_UNIT_FUNC && f77_urpend[f77_cur_unit] &&
            strcmp(f77_sname[s], f77_unit_rname(f77_cur_unit)) == 0) {
            /* the result's kind, which the scan could not tell: known now,
             * before any reference in the unit (the scan refuses callers
             * that came first) */
            if (f77_sty[s] == TY_CHAR || f77_sty[s] == TY_DCPLX)   /* bound with hidden arguments, or without */
                f77_error("this FUNCTION's result kind must be known from its unit's INTEGER, PARAMETER statements");
            f77_urty[f77_cur_unit] = f77_sty[s];
            f77_urpend[f77_cur_unit] = 0;
        }
        if (lx_t == T_SLASH && ty >= 0 && !dcolon && !f77_decl_init(s)) return;
        if (dcolon && lx_t == T_ASSIGN && lx_rp < lx_rpe && *lx_rp == '>') {
            if (!f77_decl_null(s)) return;
        } else if (dcolon && a_param) {
            if (lx_t != T_ASSIGN) { f77_error("a PARAMETER needs = value"); return; }
            if (!f77_param_def(s)) return;
        } else if (dcolon && lx_t == T_ASSIGN) {
            if (!f77_decl_init_eq(s)) return;
        }
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
    if (lx_t != T_EOF && !dcolon) return;      /* the statement's own check says so */
    if (lx_t != T_EOF) f77_error("unexpected text after the declaration");
}

/* --- COMMON and SAVE --------------------------------------------------
 *
 * COMMON blocks are a compiler problem, not a linker problem (see the
 * plan): each block is emitted as ONE named .bss object through the
 * ps_g* tables gen_data() walks, and every unit that declares the
 * block lays its own members over that same object.  The block table
 * is therefore global to the compilation; sizes take the max across
 * units.
 *
 * Layout cannot happen at the COMMON statement itself: F77 lets the
 * type and DIMENSION statements that decide each member's size come
 * before OR after it.  So the COMMON statement only records
 * membership, and f77_layout_static() -- run when the declaration part
 * closes, alongside the dummy copy-in -- assigns the offsets, rebinds
 * each member's f77_sval to GADDR(block)+offset, and drops any split
 * hi slot so doubles are stored contiguously.  The member's original
 * alloca is simply abandoned, the same trade f77_realloc_sym already
 * makes.  SAVE rides the same mechanism: a saved local becomes its own
 * one-symbol .bss object. */

#define F77_MAX_CBLK 64
#define F77_MAX_CMEM 256
#define F77_GPOOL_MAX 16384

/* Defined (tentatively) again further down, next to their own logic;
 * repeated here because COMMON/SAVE parsing needs them earlier. */
static int f77_decls_open;
static int f77_result_sym;

static char f77_cblk_name[F77_MAX_CBLK][F77_MAX_NAME + 8];  /* mangled */
static int  f77_cblk_gidx[F77_MAX_CBLK];   /* index into ps_g* */
static int  f77_ncblk;

/* Per-unit COMMON membership, in declaration order. */
static int f77_cm_sym[F77_MAX_CMEM];
static int f77_cm_blk[F77_MAX_CMEM];
static int f77_cm_n;

/* Per-unit SAVE state. */
static int f77_save_all;
static int f77_sv_sym[F77_MAX_CMEM];
static int f77_sv_n;

/* Names handed to HI_GADDR are kept by pointer, so they need storage
 * that outlives the statement buffer. */
static char f77_gpool[F77_GPOOL_MAX];
static int  f77_gpool_n;

static char *f77_gpool_name(char *a, char *b, char *c, char *d) {
    char *p;
    int need;
    need = (int)(strlen(a) + strlen(b) + strlen(c) + strlen(d)) + 1;
    if (f77_gpool_n + need > F77_GPOOL_MAX) {
        f77_error("too many static names");
        return f77_gpool;   /* garbage but safe */
    }
    p = f77_gpool + f77_gpool_n;
    strcpy(p, a);
    strcat(p, b);
    strcat(p, c);
    strcat(p, d);
    f77_gpool_n = f77_gpool_n + need;
    return p;
}

/* One zero-initialized .bss object in the tables gen_data() walks.
 * Every field is set explicitly: the parser owns these entries, and a
 * default-zero ps_ginit_start would read as an initializer list. */
static int f77_g_add(char *name, int size) {
    int i;
    i = ps_nglobals;
    if (i >= P_MAX_GLOBALS) { f77_error("too many globals"); return 0; }
    ps_gname[i] = name;
    ps_gtype[i] = TY_INT;
    ps_gsize[i] = size;
    ps_ginit[i] = 0;
    ps_ginit_hi[i] = 0;
    ps_gstr[i] = -1;
    ps_glocal[i] = 1;
    ps_gextern[i] = 0;
    ps_ginit_start[i] = -1;
    ps_ginit_count[i] = 0;
    ps_girel_start[i] = 0;
    ps_girel_count[i] = 0;
    ps_nglobals = i + 1;
    return i;
}

/* Find or create a COMMON block.  `nm` is the Fortran name; "" is
 * blank COMMON.  The mangled name is what the .bss label carries. */
static int f77_cblk_find(char *nm) {
    int i;
    char mangled[F77_MAX_NAME + 8];
    strcpy(mangled, "f77c_");
    strcat(mangled, nm);
    i = 0;
    while (i < f77_ncblk) {
        if (strcmp(f77_cblk_name[i], mangled) == 0) return i;
        i = i + 1;
    }
    if (f77_ncblk >= F77_MAX_CBLK) { f77_error("too many COMMON blocks"); return 0; }
    strcpy(f77_cblk_name[f77_ncblk], mangled);
    f77_cblk_gidx[f77_ncblk] = f77_g_add(f77_cblk_name[f77_ncblk], 0);
    ps_glocal[f77_cblk_gidx[f77_ncblk]] = 0;    /* one block for every file naming it */
    f77_ncblk = f77_ncblk + 1;
    return f77_ncblk - 1;
}

/* A COMMON block is one object for the whole program, whatever files
 * name it.  A block DATA initializes (BLOCK DATA, or DATA in a unit) is
 * defined here, global; any other is a common symbol (.comm), which the
 * linker makes one block of, the largest size, a definition elsewhere
 * winning -- emitted by f77_cblk_comm after the backend's data, the
 * backend told it is extern.  Each block was a local label: two files
 * naming /INFOC/ had two blocks, and LAPACK's testing XERBLA read the
 * INFOT and SRNAMT its callers had never set. */
static void cg_s(char *s);
static void cg_n(int v);
static void f77_cblk_finish(void) {
    int i;
    for (i = 0; i < f77_ncblk; i++) {
        int g;
        g = f77_cblk_gidx[i];
        if (ps_ginit_start[g] < 0) ps_gextern[g] = 1;
    }
}
static void f77_cblk_comm(void) {
    int i;
    for (i = 0; i < f77_ncblk; i++) {
        int g;
        g = f77_cblk_gidx[i];
        if (!ps_gextern[g]) continue;
        cg_s(".comm ");
        cg_s(ps_gname[g]);
        cg_s(", ");
        cg_n(ps_gsize[g] > 0 ? ps_gsize[g] : 4);
        cg_s(", 8\n");
    }
}

/* COMMON [/name/] a, b /name2/ c ...  -- also blank COMMON via // or a
 * bare list.  Members may carry their dimensions here. */
static void f77_stmt_common(int skip) {
    int blk;
    int s;
    char bname[F77_MAX_NAME];

    if (!f77_decls_open) {
        f77_error("COMMON after the first executable statement");
        return;
    }
    f77_scan_from(skip);
    blk = -1;                           /* bare list = blank COMMON */
    for (;;) {
        if (lx_t == T_EOF) break;
        if (lx_t == T_CONCAT) {         /* // -- blank COMMON */
            blk = -1;
            f77_tok();
        } else if (lx_t == T_SLASH) {
            f77_tok();
            if (lx_t == T_SLASH) {      /* / / -- blank COMMON */
                blk = -1;
                f77_tok();
            } else if (lx_t == T_NAME) {
                strcpy(bname, lex_name);
                f77_tok();
                if (lx_t != T_SLASH) { f77_error("expected / after COMMON block name"); return; }
                f77_tok();
                blk = f77_cblk_find(bname);
            } else {
                f77_error("bad COMMON block name");
                return;
            }
        }
        if (lx_t != T_NAME) { f77_error("expected a variable in COMMON"); return; }
        if (blk < 0) blk = f77_cblk_find("");
        s = f77_sym(lex_name);
        if (f77_sarg[s]) { f77_error("a dummy argument cannot be in COMMON"); return; }
        if (f77_sparam[s]) { f77_error("a PARAMETER cannot be in COMMON"); return; }
        if (f77_scom[s]) { f77_error("variable appears in COMMON twice"); return; }
        if (s == f77_result_sym && f77_inline_depth == 0) { f77_error("a FUNCTION's result cannot be in COMMON"); return; }
        if (!f77_seq_ok(s, "COMMON")) return;
        f77_tok();
        if (lx_t == T_LP) {             /* dimensions declared here */
            f77_parse_dims(s);
            f77_realloc_sym(s);
        }
        f77_scom[s] = 1;
        if (f77_cm_n >= F77_MAX_CMEM) { f77_error("too many COMMON members"); return; }
        f77_cm_sym[f77_cm_n] = s;
        f77_cm_blk[f77_cm_n] = blk;
        f77_cm_n = f77_cm_n + 1;
        if (lx_t == T_COMMA) f77_tok();
    }
}

/* SAVE           -- every local becomes static
 * SAVE a, /b/, c -- listed variables (a named block is already static,
 *                   so /b/ is recognised and skipped) */
/* One name SAVEd, as by the SAVE statement or the SAVE attribute. */
static int f77_save_note(int s) {
    if (f77_sv_n >= F77_MAX_CMEM) { f77_error("too many SAVE names"); return 0; }
    f77_sv_sym[f77_sv_n] = s;
    f77_sv_n = f77_sv_n + 1;
    return 1;
}

/* Does the program SAVE s itself: a blanket SAVE, the statement or the
 * attribute naming it, DATA or an initial value (which set f77_ssaved as
 * they are read)? */
static int f77_save_said(int s) {
    int i;
    if (f77_save_all || f77_ssaved[s]) return 1;
    for (i = 0; i < f77_sv_n; i++) if (f77_sv_sym[i] == s) return 1;
    return 0;
}

static void f77_stmt_save(int skip) {
    if (!f77_decls_open) {
        f77_error("SAVE after the first executable statement");
        return;
    }
    f77_scan_from(skip);
    if (lx_t == T_EOF) { f77_save_all = 1; return; }
    for (;;) {
        if (lx_t == T_SLASH) {          /* /block/ -- nothing to do */
            f77_tok();
            if (lx_t == T_NAME) f77_tok();
            if (lx_t != T_SLASH) { f77_error("expected / after SAVE block name"); return; }
            f77_tok();
        } else if (lx_t == T_NAME) {
            if (f77_sv_n >= F77_MAX_CMEM) { f77_error("too many SAVE names"); return; }
            f77_sv_sym[f77_sv_n] = f77_sym(lex_name);
            f77_sv_n = f77_sv_n + 1;
            f77_tok();
        } else {
            f77_error("bad SAVE list");
            return;
        }
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
}

/* IMPLICIT NONE, or IMPLICIT type (letter-ranges), ... -- rewrite the
 * per-unit letter map.  Symbols that already exist untyped (dummies,
 * created at bind time under the default rule) are retyped to the new
 * map, with one guarded exception: the FUNCTION result's type was
 * fixed in phase 1 for every caller to see, so an IMPLICIT that would
 * change it is refused rather than silently splitting the ABI. */
static void f77_stmt_implicit(int skip) {
    int ty;
    int s;
    int c;
    int lo;
    int hi;

    if (!f77_decls_open) {
        f77_error("IMPLICIT after the first executable statement");
        return;
    }
    f77_scan_from(skip);
    if (lx_t == T_NAME && strcmp(lex_name, "NONE") == 0) {
        if (f77_imp_said & 1) { f77_error("IMPLICIT NONE twice in one unit"); return; }
        if (f77_imp_late && !f77_ib_in) { f77_error("IMPLICIT NONE after a specification other than PARAMETER"); return; }
        f77_imp_none = F77_IMP_ALL;
        f77_imp_said |= 1;
        if (f77_imp_said == 3) f77_error("IMPLICIT NONE is the only IMPLICIT statement of its unit");
        f77_tok();
        return;
    }
    f77_imp_said |= 2;
    if (f77_imp_said == 3) { f77_error("IMPLICIT NONE is the only IMPLICIT statement of its unit"); return; }
    if (f77_imp_late && !f77_ib_in) { f77_error("IMPLICIT after a specification other than PARAMETER"); return; }
    for (;;) {
        int clen;
        int lg;
        int nar;
        clen = 1;
        lg = 0;
        nar = 0;
        if (lx_t != T_NAME) { f77_error("IMPLICIT needs a type"); return; }
        if (strcmp(lex_name, "INTEGER") == 0) ty = TY_INT;
        else if (strcmp(lex_name, "REAL") == 0) ty = TY_FLOAT;
        else if (strcmp(lex_name, "DOUBLEPRECISION") == 0) ty = TY_DOUBLE;
        else if (strcmp(lex_name, "DOUBLECOMPLEX") == 0) ty = TY_DCPLX;
        else if (strcmp(lex_name, "LOGICAL") == 0) { ty = TY_INT; lg = 1; }
        else if (strcmp(lex_name, "CHARACTER") == 0) ty = TY_CHAR;
        else if (strcmp(lex_name, "COMPLEX") == 0) ty = TY_CPLX;
        else { f77_error("IMPLICIT type not supported"); return; }
        f77_tok();
        if (lx_t == T_STAR) {
            int n;
            if (ty == TY_CHAR) { f77_tok(); clen = f77_char_len(); }
            else if (f77_star_len(&n)) { ty = f77_lenty(ty, n, lg, 1); nar = f77_lennar(ty, n, lg); }
        }
        if (clen < 0) { f77_error("IMPLICIT CHARACTER*(*) is not allowed"); return; }
        if (lx_t != T_LP) { f77_error("IMPLICIT needs (letter-ranges)"); return; }
        f77_tok();
        for (;;) {
            if (lx_t != T_NAME || lex_name[1] != 0) {
                f77_error("IMPLICIT range needs single letters");
                return;
            }
            lo = lex_name[0];
            hi = lo;
            f77_tok();
            if (lx_t == T_MINUS) {
                f77_tok();
                if (lx_t != T_NAME || lex_name[1] != 0) {
                    f77_error("IMPLICIT range needs single letters");
                    return;
                }
                hi = lex_name[0];
                f77_tok();
            }
            if (lo < 'A' || hi > 'Z' || lo > hi) {
                f77_error("bad IMPLICIT letter range");
                return;
            }
            for (c = lo; c <= hi; c++) {
                if (f77_imp_set & (1 << (c - 'A'))) {
                    char m[64];
                    sprintf(m, "the letter %c already has an IMPLICIT type", c);
                    f77_error(m);
                    return;
                }
                f77_imp_set |= 1 << (c - 'A');
                f77_imp_map[c - 'A'] = ty; f77_imp_len[c - 'A'] = clen; f77_imp_log[c - 'A'] = lg; f77_imp_nar[c - 'A'] = nar;
                f77_imp_none &= ~(1 << (c - 'A'));
            }
            if (lx_t != T_COMMA) break;
            f77_tok();
        }
        if (lx_t != T_RP) { f77_error("expected ) in IMPLICIT"); return; }
        f77_tok();
        if (lx_t != T_COMMA) break;
        f77_tok();
    }

    /* Retype symbols the default rule already created. */
    for (s = f77_scope_base; s < f77_nsym; s++) {
        if (f77_styped[s] || f77_sparam[s]) continue;
        ty = f77_imp_map[f77_sname[s][0] - 'A'];
        f77_slog[s] = f77_imp_log[f77_sname[s][0] - 'A'];
        f77_snar[s] = f77_imp_nar[f77_sname[s][0] - 'A'];
        if (ty == f77_sty[s] &&
            (ty != TY_CHAR || f77_slen[s] == f77_imp_len[f77_sname[s][0] - 'A'])) continue;
        if (s == f77_result_sym) {
            f77_error("IMPLICIT would change the FUNCTION result type; declare it in the header");
            return;
        }
        f77_sty[s] = ty;
        if (ty == TY_CHAR) f77_slen[s] = f77_imp_len[f77_sname[s][0] - 'A'];
        if (!f77_sarg[s]) f77_realloc_sym(s);
    }
}

/* PARAMETER (name = cexpr, ...) -- named constants, no storage.  The
 * symbol's type (declared or implicit, fixed by this point per F77's
 * ordering rules) decides which domain the value is served from. */
/* A PARAMETER's value: lx_t at the '=' after its name.  The PARAMETER
 * statement and the PARAMETER attribute (INTEGER, PARAMETER :: N = 3)
 * both come here.  0 on error. */
static int f77_param_array(int s);
static int f77_dt_init(int s);
static int f77_param_struct(int s);
static int f77_param_def(int s) {
        if (lx_t != T_ASSIGN) { f77_error("expected = in PARAMETER"); return 0; }
        f77_tok();
        if (f77_sty[s] == TY_DERIVED) {
            /* a structure PARAMETER: its static image, read-only */
            return f77_param_struct(s);
        }
        if (f77_srank[s] > 0) return f77_param_array(s);
        f77_cexpr();
        f77_sparam[s] = 1;
        if (f77_sty[s] == TY_CHAR) {
            if (f77_cx_ty != TY_CHAR) { f77_error("a CHARACTER PARAMETER needs a character constant"); return 0; }
            if (f77_slen[s] < 0) f77_slen[s] = f77_cx_i;       /* CHARACTER*(*) takes the constant's length */
            if (f77_slen[s] == f77_cx_i) {
                f77_spstr[s] = f77_cx_sidx;
            } else {
                /* Pad or truncate to the declared length. */
                char buf[F77_MAX_STMT];
                int k;
                for (k = 0; k < f77_slen[s] && k < F77_MAX_STMT - 1; k++)
                    buf[k] = (k < f77_cx_i) ? lex_strpool[lex_str_off[f77_cx_sidx] + k] : ' ';
                f77_spstr[s] = f77_intern_str(buf, k);
            }
        } else if (f77_cx_ty == TY_CHAR) {
            f77_error("a character constant cannot initialise a numeric PARAMETER");
            return 0;
        } else if (f77_sty[s] == TY_CPLX) {
            f77_spdval[s] = (f77_cx_ty == TY_INT) ? (double)f77_cx_i : f77_cx_d;
            f77_spdval2[s] = f77_iscx(f77_cx_ty) ? f77_cx_d2 : 0.0;
            f77_spival[s] = f77_d2i(f77_spdval[s]);
        } else if (f77_sty[s] == TY_DCPLX) {
            /* each part as its constant's type makes it: a REAL one
             * rounded to single precision, then widened */
            f77_spdval[s] = (f77_cx_ty == TY_INT) ? (double)f77_cx_i : f77_cx_part(f77_cx_d, f77_cx_ty);
            f77_spdval2[s] = f77_iscx(f77_cx_ty) ? f77_cx_d2 : 0.0;
            f77_spival[s] = f77_d2i(f77_spdval[s]);
        } else if (f77_sty[s] == TY_INT) {
            f77_spival[s] = (f77_cx_ty == TY_INT) ? f77_cx_i : f77_d2i(f77_cx_d);
            f77_spdval[s] = (double)f77_spival[s];
        } else {
            f77_spdval[s] = (f77_cx_ty == TY_INT) ? (double)f77_cx_i : f77_cx_d;
            if (f77_sty[s] == TY_FLOAT)
                f77_spdval[s] = (double)(float)f77_spdval[s];
            f77_spival[s] = f77_d2i(f77_spdval[s]);
        }
    return 1;
}

static void f77_stmt_parameter(int skip) {
    int s;
    if (!f77_decls_open) {
        f77_error("PARAMETER after the first executable statement");
        return;
    }
    f77_scan_from(skip);
    if (lx_t != T_LP) { f77_error("PARAMETER needs a parenthesised list"); return; }
    f77_tok();
    for (;;) {
        if (lx_t != T_NAME) { f77_error("PARAMETER needs a name"); return; }
        s = f77_sym(lex_name);
        if (f77_sarg[s] || f77_scom[s]) {
            f77_error("this name cannot be a PARAMETER");
            return;
        }
        f77_tok();
        if (!f77_param_def(s)) return;
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
    if (lx_t != T_RP) f77_error("expected ) after PARAMETER list");
    else f77_tok();
}

/* --- DATA -------------------------------------------------------------
 *
 * DATA gives a variable an initial value, which in F77 means STATIC
 * storage initialized at load -- so a DATA'd variable takes the SAVE
 * path, and its values are poured into the ps_ginit pool when the
 * declaration part closes and the object exists.  Parsing flattens
 * each nlist/clist pair immediately (F77 requires the shape to be
 * declared before the DATA statement, so element counts are known):
 * one (symbol, element, value) triple per initialized element. */
#define F77_MAX_DINIT 8192
static int    f77_di_sym[F77_MAX_DINIT];
static int    f77_di_elem[F77_MAX_DINIT];
static int    f77_di_ty[F77_MAX_DINIT];
static int    f77_di_i[F77_MAX_DINIT];
static double f77_di_d[F77_MAX_DINIT];
static int    f77_di_sidx[F77_MAX_DINIT];
static double f77_di_d2[F77_MAX_DINIT];
static unsigned long long f77_di_u[F77_MAX_DINIT];   /* TY_HEXC */
static int    f77_di_sub[F77_MAX_DINIT];   /* substring target: byte length, elem is a byte offset */
static int    f77_di_boff[F77_MAX_DINIT];  /* a structure's component: its byte offset in the symbol, else -1 */
static int    f77_di_sty[F77_MAX_DINIT];   /* ... its type, INTEGER*2 width, CHARACTER length */
static int    f77_di_snar[F77_MAX_DINIT];
static int    f77_di_slen[F77_MAX_DINIT];
static int    f77_di_n;

/* A DATA triple: symbol s's element elem (or, sub > 0, its bytes from
 * byte elem) takes the constant in f77_cx_*.  0 when the pool is full
 * (said). */
/* DATA's marks on the init pool (f77_layout_static), taken off for the
 * first n items again. */
static unsigned char f77_di_mark[PS_MAX_INIT_POOL];
static int f77_di_place(int i, int *off, int *sty, int *snar);
static void f77_di_unmark(int n) {
    int i; int g; int off; int sty; int snar; int esz;
    for (i = 0; i < n; i++) {
        if (f77_di_boff[i] >= 0) continue;
        g = f77_sgidx[f77_di_sym[i]];
        if (g < 0) continue;
        esz = f77_di_place(i, &off, &sty, &snar);
        if (off < 0) continue;
        memset(f77_di_mark + ps_ginit_start[g] + f77_sgoff[f77_di_sym[i]] + off, 0, (size_t)esz);
    }
}
static int f77_di_add(int s, int elem, int sub) {
    if (f77_di_n >= F77_MAX_DINIT) { f77_error("too many DATA initializers"); return 0; }
    f77_di_sym[f77_di_n] = s; f77_di_elem[f77_di_n] = elem; f77_di_sub[f77_di_n] = sub;
    f77_di_ty[f77_di_n] = f77_cx_ty; f77_di_i[f77_di_n] = f77_cx_i; f77_di_d[f77_di_n] = f77_cx_d;
    f77_di_sidx[f77_di_n] = f77_cx_sidx; f77_di_d2[f77_di_n] = f77_cx_d2; f77_di_u[f77_di_n] = f77_cx_u;
    f77_di_boff[f77_di_n] = -1;
    f77_di_n = f77_di_n + 1;
    return 1;
}
/* ... a component of type ty (nar, len) at byte boff of symbol s. */
static int f77_di_add_at(int s, int boff, int ty, int nar, int len) {
    if (!f77_di_add(s, 0, 0)) return 0;
    f77_di_boff[f77_di_n - 1] = boff; f77_di_sty[f77_di_n - 1] = ty;
    f77_di_snar[f77_di_n - 1] = nar; f77_di_slen[f77_di_n - 1] = len;
    return 1;
}

static int f77_implied_do_spans(int open, int *close_off, int *eq_off, int *items_off, int *ctl_off);
/* A constant value converted to type ty (a CHARACTER one to length len,
 * padded or cut). */
static void f77_cx_conv(int ty, int len) {
    if (ty == TY_CHAR) {
        if (f77_cx_ty != TY_CHAR) { f77_error("a numeric value for a CHARACTER constant"); return; }
        if (len >= 0 && f77_cx_i != len) {
            char buf[F77_MAX_STMT]; int k;
            for (k = 0; k < len && k < F77_MAX_STMT - 1; k++)
                buf[k] = k < f77_cx_i ? lex_strpool[lex_str_off[f77_cx_sidx] + k] : ' ';
            f77_cx_sidx = f77_intern_str(buf, k);
            f77_cx_i = k;
        }
        return;
    }
    if (f77_cx_ty == TY_CHAR) { f77_error("a character value for a numeric constant"); return; }
    if (f77_cx_ty == TY_HEXC) return;
    if (ty == TY_INT) { if (f77_cx_ty != TY_INT) f77_cx_i = f77_d2i(f77_cx_d); f77_cx_d = (double)f77_cx_i; }
    else if (ty == TY_FLOAT || ty == TY_DOUBLE) {
        if (f77_cx_ty == TY_INT) f77_cx_d = (double)f77_cx_i;
        if (ty == TY_FLOAT) f77_cx_d = (double)(float)f77_cx_d;
        f77_cx_i = f77_d2i(f77_cx_d);
    } else if (ty == TY_CPLX || ty == TY_DCPLX) {
        if (!f77_iscx(f77_cx_ty)) { f77_cx_d = f77_cx_ty == TY_INT ? (double)f77_cx_i : f77_cx_d; f77_cx_d2 = 0.0; }
        if (ty == TY_CPLX) { f77_cx_d = (double)(float)f77_cx_d; f77_cx_d2 = (double)(float)f77_cx_d2; }
    }
    f77_cx_ty = ty;
}

/* The control of a DO and of every implied DO. */
#define F77_DO_SYNTAX "a loop control is variable = first, last [, step]"
#define F77_DO_ZERO   "a loop control's step is not zero"

/* An implied DO's control among constants -- an array constructor's in
 * an initialization, DATA's -- `V = c1, c2 [, c3])`, the scanner at V
 * and left at the `)`: INTEGER constant expressions (F77 9.3, F90
 * R434).  V's binding (f77_cxb), not yet in force, or -1, said. */
static int f77_cx_do_int(int *v) {
    int nerr0;
    nerr0 = f77_nerr;
    if (f77_const_int(v) && f77_nerr == nerr0) return 1;
    if (f77_nerr == nerr0) f77_error("an implied DO among constants has INTEGER constants for its first value, limit and step");
    return 0;
}
static int f77_cx_do_control(int *c1, int *c2, int *c3) {
    int bi;
    if (lx_t != T_NAME) { f77_error(F77_DO_SYNTAX); return -1; }
    if (f77_cxb_n >= F77_MAX_CXB) { f77_error("implied DOs nested too deep"); return -1; }
    bi = f77_cxb_n;
    strcpy(f77_cxb_name[bi], lex_name);
    f77_tok();
    if (lx_t != T_ASSIGN) { f77_error(F77_DO_SYNTAX); return -1; }
    f77_tok();
    if (!f77_cx_do_int(c1)) return -1;
    if (lx_t != T_COMMA) { f77_error(F77_DO_SYNTAX); return -1; }
    f77_tok();
    if (!f77_cx_do_int(c2)) return -1;
    *c3 = 1;
    if (lx_t == T_COMMA) {
        f77_tok();
        if (!f77_cx_do_int(c3)) return -1;
    }
    if (lx_t != T_RP) { f77_error(F77_DO_SYNTAX); return -1; }
    if (*c3 == 0) { f77_error(F77_DO_ZERO); return -1; }
    return bi;
}

/* An initialization expression that may be an array (F90 7.1.6.1), at
 * the scanner: an array constructor (/ ... /) -- its values constants,
 * implied DOs, constructors, PARAMETER arrays -- RESHAPE of one, a
 * PARAMETER array, or a scalar constant expression.  Its values are
 * pushed on the pool in array element order; their count, -1 on error.
 * *scalar is set when it was a scalar. */
static int f77_cx_list(int *scalar);
static int f77_cx_items(int stop) {
    /* ac-values up to text offset stop (exclusive), comma separated */
    int n; int m; int sc;
    n = 0;
    for (;;) {
        if ((int)(lx_rts - lx_stmt) > stop || lx_t == T_EOF) break;
        if (lx_t == T_LP && !(lx_rp < lx_rpe && *lx_rp == '/')) {
            int open; int close; int eq; int items; int ctl;
            open = (int)(lx_rts - lx_stmt);
            if (f77_implied_do_spans(open, &close, &eq, &items, &ctl)) {
                /* (values, i = c1, c2 [, c3]) */
                int bi; int c1; int c2; int c3; int v;
                f77_scan_from(ctl);
                bi = f77_cx_do_control(&c1, &c2, &c3);
                if (bi < 0) return -1;
                f77_cxb_n = bi + 1;
                for (v = c1; c3 > 0 ? v <= c2 : v >= c2; v = v + c3) {
                    f77_cxb_val[bi] = v;
                    f77_scan_from(items);
                    m = f77_cx_items(ctl - 2);
                    if (m < 0) { f77_cxb_n = bi; return -1; }
                    n = n + m;
                }
                f77_cxb_n = bi;
                f77_scan_from(close);
                goto next;
            }
        }
        m = f77_cx_list(&sc);
        if (m < 0) return -1;
        n = n + m;
    next:
        if (lx_t != T_COMMA || (int)(lx_rts - lx_stmt) > stop) break;
        f77_tok();
    }
    return n;
}
static int f77_cx_list(int *scalar) {
    int n;
    *scalar = 0;
    if (lx_t == T_LP && lx_rp < lx_rpe && *lx_rp == '/') {
        int open; int close;
        open = (int)(lx_rts - lx_stmt);
        close = f77_match_paren(open);             /* past the ) of / ) */
        f77_tok(); f77_tok();
        if (lx_t == T_SLASH) n = 0;                /* (/ /): no values */
        else n = f77_cx_items(close - 3);
        if (n < 0) return -1;
        if (lx_t != T_SLASH) { f77_error("expected / ) to close an array constructor"); return -1; }
        f77_tok();
        if (lx_t != T_RP) { f77_error("expected / ) to close an array constructor"); return -1; }
        f77_tok();
        return n;
    }
    if (lx_t == T_NAME && strcmp(lex_name, "RESHAPE") == 0 && lx_rp < lx_rpe && *lx_rp == '(' && f77_sym_find("RESHAPE") < 0) {
        int base; int ns; int sc; int k; int want;
        f77_tok(); f77_tok();
        base = f77_cxp_n;
        n = f77_cx_list(&sc);
        if (n < 0) return -1;
        if (lx_t != T_COMMA) { f77_error("RESHAPE needs a SOURCE and a SHAPE"); return -1; }
        f77_tok();
        if (lx_t == T_NAME && strcmp(lex_name, "SHAPE") == 0 && lx_rp < lx_rpe && *lx_rp == '=') { f77_tok(); f77_tok(); }
        ns = f77_cx_list(&sc);
        if (ns < 0) return -1;
        want = 1;
        for (k = 0; k < ns; k++) want = want * f77_cxp[base + n + k].i;
        f77_cxp_n = base + n;                      /* the shape's values dropped */
        if (lx_t != T_RP) { f77_error("RESHAPE's PAD and ORDER in an initialization are not supported"); return -1; }
        f77_tok();
        if (want != n) { f77_error("RESHAPE's SOURCE has another number of elements than its SHAPE"); return -1; }
        return n;
    }
    if (lx_t == T_NAME && lx_rp < lx_rpe && *lx_rp == '(' && f77_sym_find(lex_name) >= 0 && f77_sparr[f77_sym_find(lex_name)] &&
        f77_paren_has_colon_at((int)(lx_rp - lx_stmt))) {
        /* a section of a rank-1 PARAMETER array, lo:hi[:stride] */
        int s; int lo; int hi; int st; int v;
        s = f77_sym_find(lex_name);
        if (f77_srank[s] != 1 || f77_sparr_at[s] < 0) { f77_error("a section of a PARAMETER array in an initialization is of a rank-1 one of this unit"); return -1; }
        f77_tok(); f77_tok();
        lo = f77_slo[s][0]; hi = f77_slo[s][0] + f77_sext[s][0] - 1; st = 1;
        if (lx_t != T_COLON) { f77_cexpr(); lo = f77_cx_i; }
        if (lx_t != T_COLON) { f77_error("expected : in a section"); return -1; }
        f77_tok();
        if (lx_t != T_COLON && lx_t != T_RP) { f77_cexpr(); hi = f77_cx_i; }
        if (lx_t == T_COLON) { f77_tok(); f77_cexpr(); st = f77_cx_i; }
        if (lx_t != T_RP || st == 0) { f77_error("bad section of a PARAMETER array"); return -1; }
        f77_tok();
        n = 0;
        for (v = lo; st > 0 ? v <= hi : v >= hi; v = v + st) {
            if (v < f77_slo[s][0] || v >= f77_slo[s][0] + f77_sext[s][0]) { f77_error("a section outside its PARAMETER array"); return -1; }
            f77_cx_load(&f77_cxp[f77_sparr_at[s] + v - f77_slo[s][0]]);
            f77_cxp_push();
            n = n + 1;
        }
        return n;
    }
    if (lx_t == T_NAME && !(lx_rp < lx_rpe && *lx_rp == '(')) {
        int s;
        s = f77_sym_find(lex_name);
        if (s >= 0 && f77_sparr[s]) {
            int k; int ne;
            if (f77_sparr_at[s] < 0) { f77_error("a module's PARAMETER array in an initialization is not supported"); return -1; }
            ne = f77_sym_nelem(s);
            for (k = 0; k < ne; k++) { f77_cx_load(&f77_cxp[f77_sparr_at[s] + k]); f77_cxp_push(); }
            f77_tok();
            return ne;
        }
    }
    f77_cexpr();
    if (lx_t == T_STAR || lx_t == T_SLASH && !(lx_rp < lx_rpe && *lx_rp == ')')) { f77_error("bad constant expression"); return -1; }
    f77_cxp_push();
    *scalar = 1;
    return 1;
}

/* A structure constructor of type dt as an initial value (F90 7.1.6.1),
 * at the scanner: each component's value into symbol s's static image
 * from byte boff -- nested constructors, array components' values (a
 * scalar for all its elements).  0 on error (said). */
static int f77_dt_cinit(int s, int dt, int boff) {
    int c;
    if (lx_t == T_NAME && !(lx_rp < lx_rpe && *lx_rp == '(')) {
        /* a structure PARAMETER of this unit: its values again */
        int p; int i; int n0;
        p = f77_sym_find(lex_name);
        if (p >= 0 && f77_sparr[p] && f77_sty[p] == TY_DERIVED) {
            int got;
            if (f77_sdt[p] != dt || f77_srank[p] != 0) { f77_error("a structure PARAMETER of another type or shape"); return 0; }
            n0 = 0;
            got = f77_sparr_at[p] >= 0;
            if (!got) { f77_error("a structure PARAMETER whose value is not here"); return 0; }
            for (i = 0; i < f77_sparr_cnt[p]; i++) {
                F77Cx *c;
                c = &f77_cxp[f77_sparr_at[p] + i];
                f77_cx_load(c);
                if (!f77_di_add_at(s, boff + c->boff, c->sty, c->snar, c->slen)) return 0;
            }
            (void)n0;
            f77_tok();
            return 1;
        }
    }
    if (lx_t != T_NAME || f77_dt_find(lex_name) != dt || !(lx_rp < lx_rpe && *lx_rp == '(')) {
        char m[F77_MAX_NAME + 60];
        sprintf(m, "the initial value of a TYPE(%s) is its structure constructor", f77_dt_name[dt]);
        f77_error(m);
        return 0;
    }
    f77_tok(); f77_tok();
    for (c = f77_dt_c0[dt]; c < f77_dt_c0[dt] + f77_dt_nc[dt]; c++) {
        int off;
        off = boff + f77_dc_off[c];
        if (c > f77_dt_c0[dt]) {
            if (lx_t != T_COMMA) { f77_error("too few values in a structure constructor"); return 0; }
            f77_tok();
        }
        if (f77_dc_ptr[c] == 1 && f77_null_here()) {
            /* a POINTER component: NULL() (Fortran 95), the one constant it has */
            f77_cx_ty = TY_INT; f77_cx_i = 0; f77_cx_d = 0.0;
            if (!f77_di_add_at(s, off, TY_INT, 0, 0)) return 0;
            continue;
        }
        if (f77_dc_ptr[c]) { f77_error("a POINTER component's initial value is NULL(); an ALLOCATABLE one has none"); return 0; }
        if (f77_dc_ty[c] == TY_DERIVED) {
            int ne; int k;
            ne = 1;
            for (k = 0; k < f77_dc_rank[c]; k++) ne = ne * f77_dc_ext[c][k];
            if (f77_dc_rank[c] > 0) { f77_error("an array component of structures in an initial value is not supported"); return 0; }
            if (!f77_dt_cinit(s, f77_dc_dt[c], off)) return 0;
            continue;
        }
        {
            int base; int n; int sc; int k; int ne; int esz;
            ne = 1;
            for (k = 0; k < f77_dc_rank[c]; k++) ne = ne * f77_dc_ext[c][k];
            base = f77_cxp_n;
            n = f77_cx_list(&sc);
            if (n < 0) return 0;
            if (!sc && n != ne) { f77_error("a component's value has another number of elements"); f77_cxp_n = base; return 0; }
            if (!sc && f77_dc_rank[c] == 0) { f77_error("an array value for a scalar component"); f77_cxp_n = base; return 0; }
            esz = f77_dc_ty[c] == TY_CHAR ? f77_dc_len[c] : f77_dc_nar[c] ? f77_dc_nar[c] :
                  f77_dc_ty[c] == TY_CPLX ? 8 : f77_dc_ty[c] == TY_DCPLX ? 16 : ty_size(f77_dc_ty[c]);
            for (k = 0; k < ne; k++) {
                f77_cx_load(&f77_cxp[base + (sc ? 0 : k)]);
                if ((f77_cx_ty == TY_CHAR) != (f77_dc_ty[c] == TY_CHAR)) { f77_error("a component's value is of another type"); f77_cxp_n = base; return 0; }
                if (!f77_di_add_at(s, off + k * esz, f77_dc_ty[c], f77_dc_nar[c], f77_dc_len[c])) { f77_cxp_n = base; return 0; }
            }
            f77_cxp_n = base;
        }
    }
    if (lx_t != T_RP) { f77_error("too many values in a structure constructor"); return 0; }
    f77_tok();
    return 1;
}

/* The initial value of a structure, or an array of them, s: a
 * constructor (every element's), or (/ constructors /). */
static int f77_dt_init(int s) {
    int ne; int k; int dt;
    dt = f77_sdt[s];
    ne = f77_srank[s] > 0 ? f77_sym_nelem(s) : 1;
    if (dt < 0) { f77_error("an initial value of a structure of no type here"); return 0; }
    if (f77_dt_nalloc(dt) != 0) { f77_error("an initial value of a type with ALLOCATABLE components is not supported"); return 0; }
    if (!f77_scom[s]) f77_ssaved[s] = 1;
    if (lx_t == T_LP && lx_rp < lx_rpe && *lx_rp == '/') {
        if (f77_srank[s] == 0) { f77_error("an array value for a scalar"); return 0; }
        f77_tok(); f77_tok();
        for (k = 0; k < ne; k++) {
            if (k > 0) { if (lx_t != T_COMMA) { f77_error("too few values in the array constructor"); return 0; } f77_tok(); }
            if (!f77_dt_cinit(s, dt, k * f77_dt_size[dt])) return 0;
        }
        if (lx_t != T_SLASH) { f77_error("too many values in the array constructor"); return 0; }
        f77_tok();
        if (lx_t != T_RP) { f77_error("expected / ) to close an array constructor"); return 0; }
        f77_tok();
        return 1;
    }
    {
        /* one constructor: parsed once per element, from its text */
        int at;
        at = (int)(lx_rts - lx_stmt);
        for (k = 0; k < ne; k++) {
            f77_scan_from(at);
            if (!f77_dt_cinit(s, dt, k * f77_dt_size[dt])) return 0;
        }
    }
    return 1;
}

/* A structure PARAMETER: its static image, read-only, and its component
 * values kept (f77_sparr_at, f77_sparr_cnt) for initial values and USE. */
static int f77_param_struct(int s) {
    int i0; int i;
    i0 = f77_di_n;
    if (!f77_dt_init(s)) return 0;
    f77_sparr[s] = 1;
    f77_sparr_at[s] = f77_cxp_n;
    f77_sparr_cnt[s] = 0;
    for (i = i0; i < f77_di_n; i++) {
        int q;
        f77_cx_ty = f77_di_ty[i]; f77_cx_i = f77_di_i[i]; f77_cx_d = f77_di_d[i];
        f77_cx_sidx = f77_di_sidx[i]; f77_cx_d2 = f77_di_d2[i]; f77_cx_u = f77_di_u[i];
        q = f77_cxp_push();
        f77_cxp[q].boff = f77_di_boff[i]; f77_cxp[q].sty = f77_di_sty[i];
        f77_cxp[q].snar = f77_di_snar[i]; f77_cxp[q].slen = f77_di_slen[i];
        f77_sparr_cnt[s] = f77_sparr_cnt[s] + 1;
    }
    return 1;
}

/* name = value of a PARAMETER array (F90 5.1.2.1): its values, each of
 * its type, kept for constant expressions (f77_sparr_at) and given to
 * its static storage as DATA would. */
static int f77_param_array(int s) {
    int base; int n; int sc; int k; int ne;
    if (f77_adjustable(s) || f77_sassz[s] || f77_salloc[s]) { f77_error("a PARAMETER array's shape is constant"); return 0; }
    base = f77_cxp_n;
    f77_cxb_n = 0;
    n = f77_cx_list(&sc);
    if (n < 0) return 0;
    ne = f77_sym_nelem(s);
    if (sc) {
        for (k = 1; k < ne; k++) { f77_cx_load(&f77_cxp[base]); f77_cxp_push(); }
        n = ne;
    }
    if (n != ne) { f77_error("a PARAMETER array's value has another number of elements"); return 0; }
    for (k = 0; k < ne; k++) {
        f77_cx_load(&f77_cxp[base + k]);
        f77_cx_conv(f77_sty[s], f77_sty[s] == TY_CHAR ? f77_slen[s] : -1);
        f77_cx_save(&f77_cxp[base + k]);
        if (!f77_di_add(s, k, 0)) return 0;
    }
    f77_sparr[s] = 1;
    f77_sparr_at[s] = base;
    if (!f77_scom[s]) f77_ssaved[s] = 1;
    return 1;
}


/* Z'1F' or O'17' (MIL-STD-1753): digits of base 16 or 8 into
 * f77_cx_u.  Digits past 64 bits push the leftmost out, as the item
 * would.  Returns 0 if one of the digits is not. */
static int f77_bitconst(const char *d, int n, int base) {
    unsigned long long v;
    int k;
    int x;
    char c;
    if (n == 0) return 0;
    v = 0;
    for (k = 0; k < n; k++) {
        c = d[k];
        if (c >= '0' && c <= '9') x = c - '0';
        else if (c >= 'A' && c <= 'F') x = c - 'A' + 10;
        else if (c >= 'a' && c <= 'f') x = c - 'a' + 10;
        else return 0;
        if (x >= base) return 0;
        if (v > (~0ULL - (unsigned long long)x) / (unsigned long long)base) return 0;   /* past 64 bits */
        v = v * (unsigned long long)base + (unsigned long long)x;
    }
    f77_cx_ty = TY_HEXC;
    f77_cx_u = v;
    f77_cx_i = (int)(unsigned int)v;
    f77_cx_d = (double)f77_cx_i;
    return 1;
}

/* One DATA constant: sign, literal, .TRUE./.FALSE., or a PARAMETER
 * name.  NOT f77_cexpr: `/` is the value-list delimiter here, and the
 * evaluator would read it as division. */
static int f77_dcv_log;     /* the DATA constant just read: 1 LOGICAL, 0 numeric, -1 either */
static void f77_data_const(void) {
    int neg;
    neg = 0;
    f77_dcv_log = -1;
    if (lx_t == T_MINUS) { neg = 1; f77_tok(); }
    else if (lx_t == T_PLUS) f77_tok();
    if (lx_t == T_ICON) { f77_icon_fits(); f77_cx_ty = TY_INT; f77_cx_i = lex_ival; f77_cx_d = (double)lex_ival; f77_tok(); f77_dcv_log = 0; }
    else if (lx_t == T_RCON) { f77_cx_ty = TY_FLOAT; f77_cx_d = (double)(float)lex_dval; f77_cx_i = f77_d2i(f77_cx_d); f77_tok(); f77_dcv_log = 0; }
    else if (lx_t == T_DCON) { f77_cx_ty = TY_DOUBLE; f77_cx_d = lex_dval; f77_cx_i = f77_d2i(lex_dval); f77_tok(); f77_dcv_log = 0; }
    else if (lx_t == T_TRUE)  { f77_cx_ty = TY_INT; f77_cx_i = 1; f77_cx_d = 1.0; f77_tok(); f77_dcv_log = 1; }
    else if (lx_t == T_FALSE) { f77_cx_ty = TY_INT; f77_cx_i = 0; f77_cx_d = 0.0; f77_tok(); f77_dcv_log = 1; }
    else if (lx_t == T_SCON) { f77_cx_ty = TY_CHAR; f77_cx_sidx = lex_sidx; f77_cx_i = lex_slen; f77_cx_d = 0.0; f77_tok(); }
    else if (lx_t == T_LP) {
        /* (re, im) */
        double re;
        int rty;
        f77_tok();
        f77_data_const();
        rty = f77_cx_ty;
        re = f77_cx_part(f77_cx_d, rty);
        if (lx_t != T_COMMA) { f77_error("expected , in complex constant"); return; }
        f77_tok();
        f77_data_const();
        if (lx_t != T_RP) { f77_error("expected ) after complex constant"); return; }
        f77_tok();
        f77_cx_d2 = f77_cx_part(f77_cx_d, f77_cx_ty);
        f77_cx_ty = (rty == TY_DOUBLE || f77_cx_ty == TY_DOUBLE) ? TY_DCPLX : TY_CPLX;
        f77_cx_d = re;
        f77_cx_i = f77_d2i(re);
    }
    else if (lx_t == T_NAME) {
        int s;
        char nm[F77_MAX_NAME];
        strcpy(nm, lex_name);
        f77_tok();
        if (nm[1] == 0 && (nm[0] == 'Z' || nm[0] == 'O' || nm[0] == 'B') && lx_t == T_SCON) {
            /* Z'..' and O'..' (MIL-STD-1753), B'..' (F90 5.2.9) */
            if (neg) { f77_error("a sign cannot precede a binary, octal or hexadecimal constant"); neg = 0; }
            if (!f77_bitconst(lex_strpool + lex_str_off[lex_sidx], lex_slen, nm[0] == 'Z' ? 16 : nm[0] == 'O' ? 8 : 2))
                f77_error(nm[0] == 'Z' ? "bad hexadecimal constant" : nm[0] == 'O' ? "bad octal constant" : "bad binary constant");
            f77_tok();
            return;
        }
        s = f77_sym(nm);
        if (!f77_sparam[s]) { f77_error("DATA value must be a constant"); f77_cx_ty = TY_INT; f77_cx_i = 0; f77_cx_d = 0.0; return; }
        f77_cx_ty = f77_sty[s];
        f77_cx_i = f77_spival[s];
        f77_cx_d = f77_spdval[s];
        f77_cx_d2 = f77_spdval2[s];
        if (f77_cx_ty == TY_CHAR) { f77_cx_sidx = f77_spstr[s]; f77_cx_i = f77_slen[s]; }
        else if (f77_cx_ty != TY_DERIVED) f77_dcv_log = f77_cx_ty == TY_INT && f77_slog[s];
    } else {
        f77_error("DATA value must be a constant");
        f77_cx_ty = TY_INT; f77_cx_i = 0; f77_cx_d = 0.0;
        return;
    }
    if (neg) { f77_cx_i = 0 - f77_cx_i; f77_cx_d = 0.0 - f77_cx_d; }
}

#define F77_MAX_DTGT 1024
static int f77_dt_sym[F77_MAX_DTGT];
static int f77_dt_start[F77_MAX_DTGT];   /* element index, or byte offset for a substring */
static int f77_dt_count[F77_MAX_DTGT];   /* elements, or 1 */
static int f77_dt_sublen[F77_MAX_DTGT];  /* substring length, 0 = not a substring */
static int f77_dt_n;

/* Constant bindings of implied-DO variables while a DATA target list
 * is expanded; f77_cprimary consults them before PARAMETERs. */
static int f77_implied_do_spans(int open, int *close_off, int *eq_off, int *items_off, int *ctl_off);

/* One DATA target: name, name(subscripts), name(e1:e2), or an
 * implied-DO (items, var = c1, c2 [, c3]) expanded here at compile time.
 * `stop` is the statement offset where this list ends (the comma before
 * an enclosing implied-DO's control, or the statement end). Returns 0
 * on error. */
static int f77_data_target(int stop) {
    int s;
    int k;
    if (lx_t == T_LP) {
        int open_off; int close_off; int eq_off; int items_off; int ctl_off;
        int c1; int c2; int c3; int v;
        int bi;
        open_off = (int)(lx_rts - lx_stmt);
        if (!f77_implied_do_spans(open_off, &close_off, &eq_off, &items_off, &ctl_off)) {
            f77_error("bad parenthesised DATA item");
            return 0;
        }
        f77_scan_from(ctl_off);
        bi = f77_cx_do_control(&c1, &c2, &c3);
        if (bi < 0) return 0;
        f77_cxb_n = bi + 1;
        for (v = c1; c3 > 0 ? v <= c2 : v >= c2; v = v + c3) {
            f77_cxb_val[bi] = v;
            f77_scan_from(items_off);
            for (;;) {
                if (!f77_data_target(ctl_off - 1)) { f77_cxb_n = bi; return 0; }
                if (lx_t != T_COMMA || (int)(lx_rts - lx_stmt) >= ctl_off - 1) break;
                f77_tok();
                if ((int)(lx_rts - lx_stmt) >= ctl_off) break;
            }
        }
        f77_cxb_n = bi;
        f77_scan_from(close_off);
        return 1;
    }
    if (lx_t != T_NAME) { f77_error("expected a variable in DATA"); return 0; }
    s = f77_sym(lex_name);
    if (f77_sarg[s]) { f77_error("a dummy argument cannot appear in DATA"); return 0; }
    if (f77_sparam[s]) { f77_error("a PARAMETER cannot appear in DATA"); return 0; }
    if (s == f77_result_sym && f77_inline_depth == 0) { f77_error("a FUNCTION's result cannot appear in DATA"); return 0; }
    f77_tok();
    if (f77_dt_n >= F77_MAX_DTGT) { f77_error("too many DATA items"); return 0; }
    f77_dt_sym[f77_dt_n] = s;
    f77_dt_sublen[f77_dt_n] = 0;
    if (lx_t == T_LP && f77_srank[s] > 0) {
        /* Constant subscripts -> one element. */
        int elem;
        int stride;
        int d;
        elem = 0;
        stride = 1;
        d = 0;
        f77_tok();
        for (;;) {
            if (f77_adjustable(s)) { f77_error("adjustable array in DATA"); return 0; }
            f77_cexpr();
            if (f77_cx_ty != TY_INT) { f77_error("DATA subscript must be an integer constant"); return 0; }
            if (d >= f77_srank[s]) { f77_error("too many DATA subscripts"); return 0; }
            if (f77_cx_i < f77_slo[s][d] ||
                f77_cx_i >= f77_slo[s][d] + f77_sext[s][d]) {
                f77_error("DATA subscript out of bounds");
                return 0;
            }
            elem = elem + (f77_cx_i - f77_slo[s][d]) * stride;
            stride = stride * f77_sext[s][d];
            d = d + 1;
            if (lx_t != T_COMMA) break;
            f77_tok();
        }
        if (lx_t != T_RP) { f77_error("expected ) after DATA subscripts"); return 0; }
        if (d != f77_srank[s]) { f77_error("wrong number of DATA subscripts"); return 0; }
        f77_tok();
        f77_dt_start[f77_dt_n] = elem;
        f77_dt_count[f77_dt_n] = 1;
    } else if (f77_srank[s] > 0) {
        if (f77_adjustable(s)) { f77_error("adjustable array in DATA"); return 0; }
        f77_dt_start[f77_dt_n] = 0;
        f77_dt_count[f77_dt_n] = f77_sym_nelem(s);
    } else {
        f77_dt_start[f77_dt_n] = 0;
        f77_dt_count[f77_dt_n] = 1;
    }
    if (lx_t == T_LP && f77_sty[s] == TY_CHAR) {
        /* (e1:e2) substring of the element or scalar: a byte range */
        int e1; int e2;
        f77_tok();
        e1 = 1; e2 = f77_slen[s];
        if (lx_t != T_COLON) { f77_cexpr(); e1 = f77_cx_i; }
        if (lx_t != T_COLON) { f77_error("expected : in DATA substring"); return 0; }
        f77_tok();
        if (lx_t != T_RP) { f77_cexpr(); e2 = f77_cx_i; }
        if (lx_t != T_RP) { f77_error("expected ) after DATA substring"); return 0; }
        f77_tok();
        f77_dt_start[f77_dt_n] = f77_dt_start[f77_dt_n] * f77_esize(s) + (e1 - 1);
        f77_dt_count[f77_dt_n] = 1;
        f77_dt_sublen[f77_dt_n] = e2 - e1 + 1;
    }
    if (!f77_scom[s]) f77_ssaved[s] = 1;   /* DATA implies static storage */
    f77_dt_n = f77_dt_n + 1;
    (void)stop;
    return 1;
}

/* The value list of DATA (or of a type statement's /c/), from the first
 * value up to the closing /, poured across f77_dt_* in order.  Returns 0
 * on error. */
static int f77_data_values(void) {
    int ti;       /* target index */
    int te;       /* elements consumed within target ti */
    int rep;
    ti = 0;
    te = 0;
    for (;;) {
        if (lx_t == T_SLASH) break;
        f77_data_const();
        rep = 1;
        if (lx_t == T_STAR) {   /* r*c: what we parsed was the count */
            if (f77_cx_ty != TY_INT || f77_cx_i <= 0) {
                f77_error("DATA repeat count must be a positive integer");
                return 0;
            }
            rep = f77_cx_i;
            f77_tok();
            f77_data_const();
        }
        while (rep > 0) {
            while (ti < f77_dt_n && te >= f77_dt_count[ti]) { ti = ti + 1; te = 0; }
            if (ti >= f77_dt_n) { f77_error("more DATA values than variables"); return 0; }
            if (f77_dcv_log >= 0 && f77_sty[f77_dt_sym[ti]] != TY_CHAR && f77_sty[f77_dt_sym[ti]] != TY_DERIVED &&
                f77_dcv_log != (f77_sty[f77_dt_sym[ti]] == TY_INT && f77_slog[f77_dt_sym[ti]])) {
                f77_error(f77_dcv_log ? "a LOGICAL value for a numeric item in DATA" : "a numeric value for a LOGICAL item in DATA");
                return 0;
            }
            if (!f77_di_add(f77_dt_sym[ti], f77_dt_sublen[ti] ? f77_dt_start[ti] : f77_dt_start[ti] + te, f77_dt_sublen[ti])) return 0;
            te = te + 1;
            rep = rep - 1;
        }
        if (lx_t == T_COMMA) { f77_tok(); continue; }
        break;
    }
    while (ti < f77_dt_n && te >= f77_dt_count[ti]) { ti = ti + 1; te = 0; }
    if (ti < f77_dt_n) { f77_error("fewer DATA values than variables"); return 0; }
    return 1;
}

/* INTEGER K/3/, A(2)/1,2/ -- initial values in a type statement
 * (IBM's FORTRAN IV and VS FORTRAN; found by fort370), the same as DATA for the whole
 * entity; lx_t is at the opening /.  They had been skipped, and with
 * them everything after in the statement.  Returns 0 on error. */
/* INTEGER :: K = 3 (Fortran 90): an initial value, as DATA gives one -- static
 * storage, and for an array the value in every element (a scalar
 * initializer broadcasts).  lx_t at the '='.  An array constructor is
 * milestone 3's.  Returns 0 on error. */
static int f77_decl_init_eq(int s) {
    int k;
    int n;
    if (f77_sptr[s]) { f77_error("a POINTER's initial value is => NULL()"); return 0; }
    if (f77_sarg[s]) { f77_error("a dummy argument cannot be given an initial value"); return 0; }
    if (f77_srank[s] > 0 && f77_adjustable(s)) { f77_error("adjustable array given an initial value"); return 0; }
    f77_tok();
    f77_cxb_n = 0;
    if (f77_sty[s] == TY_DERIVED) return f77_dt_init(s);
    {
        /* the value: a scalar, every element's; or an array's values in
         * array element order (a constructor, RESHAPE, a PARAMETER array) */
        int base; int m; int sc;
        base = f77_cxp_n;
        m = f77_cx_list(&sc);
        if (m < 0) return 0;
        f77_cxp_n = base;
        if (!sc) {
            if (f77_srank[s] == 0) { f77_error("an array value for a scalar"); return 0; }
            if (m != f77_sym_nelem(s)) { f77_error("an initial value with another number of elements than the array"); return 0; }
            if (!f77_scom[s]) f77_ssaved[s] = 1;
            for (k = 0; k < m; k++) {
                f77_cx_load(&f77_cxp[base + k]);
                if (!f77_di_add(s, k, 0)) return 0;
            }
            return 1;
        }
        f77_cx_load(&f77_cxp[base]);
    }
    if (!f77_scom[s]) f77_ssaved[s] = 1;   /* an initial value implies SAVE (F90 5.1) */
    n = f77_srank[s] > 0 ? f77_sym_nelem(s) : 1;
    for (k = 0; k < n; k++) {
        if (!f77_di_add(s, k, 0)) return 0;
    }
    return 1;
}

/* NULL() at lx_t (Fortran 95 13.14.79), read: 1, or 0 with nothing read. */
static int f77_null_here(void) {
    if (lx_t != T_NAME || strcmp(lex_name, "NULL") != 0 || !(lx_rp + 1 < lx_rpe && lx_rp[0] == '(' && lx_rp[1] == ')')) return 0;
    f77_tok(); f77_tok(); f77_tok();
    return 1;
}

/* name => NULL() in a declaration (Fortran 95 5.1): the POINTER starts
 * disassociated.  A component's is its type's default initialization; a
 * variable's is an initial value, so static storage -- which is zero.
 * lx_t at the '='.  Returns 0 on error. */
static int f77_decl_null(int s) {
    f77_tok(); f77_tok();
    if (!f77_null_here()) { f77_error("a POINTER's initial value is => NULL()"); return 0; }
    if (!f77_sptr[s]) { f77_error("=> NULL() is a POINTER's initial value"); return 0; }
    if (f77_sarg[s]) { f77_error("a dummy argument cannot be given an initial value"); return 0; }
    if (f77_td_in) {
        f77_cx_ty = TY_INT; f77_cx_i = 0; f77_cx_d = 0.0;
        return f77_di_add_at(s, 0, TY_INT, 0, 0);
    }
    if (!f77_scom[s]) f77_ssaved[s] = 1;
    return 1;
}

static int f77_decl_init(int s) {
    if (f77_td_in) { f77_error("a component's default initialization is written = value"); return 0; }
    if (f77_sarg[s]) { f77_error("a dummy argument cannot be given an initial value"); return 0; }
    if (f77_srank[s] > 0 && f77_adjustable(s)) { f77_error("adjustable array given an initial value"); return 0; }
    f77_dt_n = 1;
    f77_cxb_n = 0;
    f77_dt_sym[0] = s;
    f77_dt_start[0] = 0;
    f77_dt_count[0] = f77_srank[s] > 0 ? f77_sym_nelem(s) : 1;
    f77_dt_sublen[0] = 0;
    if (!f77_scom[s]) f77_ssaved[s] = 1;   /* DATA implies static storage */
    f77_tok();
    if (!f77_data_values()) return 0;
    if (lx_t != T_SLASH) { f77_error("expected / after initial values"); return 0; }
    f77_tok();
    return 1;
}


/* DATA statements f77_data_ahead took, by line */
#define F77_MAX_LATE_DATA 256
static int f77_ldata_line[F77_MAX_LATE_DATA];
static int f77_ldata_n;
static void f77_stmt_data(int skip) {
    int s;
    int k;

    if (!f77_decls_open) {
        for (k = 0; k < f77_ldata_n; k++) if (f77_ldata_line[k] == lx_stmt_line) return;   /* f77_data_ahead took it */
        f77_error("DATA after the first executable statement");
        return;
    }
    f77_scan_from(skip);
    for (;;) {
        /* --- the variable list, up to the opening / --- */
        f77_dt_n = 0;
        f77_cxb_n = 0;
        for (;;) {
            if (!f77_data_target(lx_stmt_len)) return;
            if (lx_t != T_COMMA) break;
            f77_tok();
        }
        if (lx_t != T_SLASH) { f77_error("expected / before DATA values"); return; }
        f77_tok();

        if (!f77_data_values()) return;
        if (lx_t != T_SLASH) { f77_error("expected / after DATA values"); return; }
        f77_tok();
        if (lx_t == T_COMMA) f77_tok();
        if (lx_t == T_EOF) break;
    }
}

/* EQUIVALENCE (a, b(2), c(1,2)), (d, e) ... -- record the pairs.  An
 * array element with constant subscripts (or a single subscript into a
 * multi-dimensional array, which F77 allows here) gives a byte offset;
 * a bare array name means its first element. */
static int f77_eq_offset(int s) {
    int elem;
    int stride;
    int d;
    int n;
    int subs[F77_MAX_RANK];
    if (lx_t != T_LP) return 0;
    if (f77_srank[s] == 0 && f77_sty[s] == TY_CHAR) {
        /* (e1:e2) on a scalar: the offset is e1-1 */
        int e1;
        f77_tok();
        e1 = 1;
        if (lx_t != T_COLON) { f77_cexpr(); e1 = f77_cx_i; }
        if (lx_t != T_COLON) { f77_error("expected : in EQUIVALENCE substring"); return 0; }
        f77_tok();
        if (lx_t != T_RP) f77_cexpr();
        if (lx_t != T_RP) { f77_error("expected ) in EQUIVALENCE"); return 0; }
        f77_tok();
        return e1 - 1;
    }
    if (f77_srank[s] == 0) { f77_error("subscript on a scalar in EQUIVALENCE"); return 0; }
    f77_tok();
    n = 0;
    for (;;) {
        f77_cexpr();
        if (f77_cx_ty != TY_INT) { f77_error("EQUIVALENCE subscript must be an integer constant"); return 0; }
        if (n < F77_MAX_RANK) subs[n] = f77_cx_i;
        n = n + 1;
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
    if (lx_t != T_RP) { f77_error("expected ) in EQUIVALENCE"); return 0; }
    f77_tok();
    if (f77_adjustable(s)) { f77_error("adjustable array in EQUIVALENCE"); return 0; }
    if (n == 1 && f77_srank[s] > 1) {
        elem = subs[0] - 1;                 /* linear element number */
    } else {
        if (n != f77_srank[s]) { f77_error("wrong number of EQUIVALENCE subscripts"); return 0; }
        elem = 0;
        stride = 1;
        for (d = 0; d < n; d++) {
            elem = elem + (subs[d] - f77_slo[s][d]) * stride;
            stride = stride * f77_sext[s][d];
        }
    }
    return elem * f77_esize(s);
}

static void f77_stmt_equivalence(int skip) {
    int sa;
    int oa;
    int sb;
    int ob;
    if (!f77_decls_open) {
        f77_error("EQUIVALENCE after the first executable statement");
        return;
    }
    f77_scan_from(skip);
    for (;;) {
        if (lx_t != T_LP) { f77_error("EQUIVALENCE needs a parenthesised list"); return; }
        f77_tok();
        if (lx_t != T_NAME) { f77_error("expected a variable in EQUIVALENCE"); return; }
        sa = f77_sym(lex_name);
        f77_tok();
        oa = f77_eq_offset(sa);
        if (lx_t != T_COMMA) { f77_error("EQUIVALENCE needs at least two items"); return; }
        while (lx_t == T_COMMA) {
            f77_tok();
            if (lx_t != T_NAME) { f77_error("expected a variable in EQUIVALENCE"); return; }
            sb = f77_sym(lex_name);
            f77_tok();
            ob = f77_eq_offset(sb);
            if (f77_sarg[sa] || f77_sarg[sb]) { f77_error("a dummy argument cannot be in EQUIVALENCE"); return; }
            if (f77_sparam[sa] || f77_sparam[sb]) { f77_error("a PARAMETER cannot be in EQUIVALENCE"); return; }
            if (!f77_seq_ok(sa, "EQUIVALENCE") || !f77_seq_ok(sb, "EQUIVALENCE")) return;
            if (f77_eq_n >= F77_MAX_EQ) { f77_error("too many EQUIVALENCE pairs"); return; }
            f77_eq_sa[f77_eq_n] = sa; f77_eq_oa[f77_eq_n] = oa;
            f77_eq_sb[f77_eq_n] = sb; f77_eq_ob[f77_eq_n] = ob;
            f77_eq_n = f77_eq_n + 1;
        }
        if (lx_t != T_RP) { f77_error("expected ) in EQUIVALENCE"); return; }
        f77_tok();
        if (lx_t == T_COMMA) f77_tok();
        if (lx_t == T_EOF) break;
    }
}

/* Union-find with offsets: addr(s) = addr(root) + *off. */
static int f77_eq_find(int s, int *off) {
    int o;
    o = 0;
    while (f77_eq_parent[s] != s) {
        o = o + f77_eq_delta[s];
        s = f77_eq_parent[s];
    }
    *off = o;
    return s;
}

/* The static object `prefix`<unit>_<name> of the unit being compiled,
 * made on first use.  A subprogram and its ENTRY points are one
 * subprogram with one set of statics, so they are named after the
 * parent, and an ENTRY compiled after it finds the object already
 * there (each had had its own: a SAVEd K set through one entry was
 * not the K the other read). */
static int f77_static_obj(char *prefix, char *name, int size, char **out) {
    int fam;
    int g;
    char *nm;
    fam = f77_cur_unit;
    if (fam >= 0 && f77_uentry_parent[fam] >= 0) fam = f77_uentry_parent[fam];
    nm = f77_gpool_name(prefix, f77_uname[fam], "_", name);
    for (g = 0; g < ps_nglobals; g++) {
        if (strcmp(ps_gname[g], nm) == 0) {
            if (size > ps_gsize[g]) ps_gsize[g] = size;
            *out = ps_gname[g];
            return g;
        }
    }
    *out = nm;
    return f77_g_add(nm, size);
}

/* Rebind symbol `s` to static storage at `name`+`off`.  The GADDR (and
 * ADDI) land in whatever block is current -- the declaration part, so
 * the entry block, which dominates every use. */
static void f77_bind_static(int s, char *name, int off) {
    int ga;
    int old;
    int j;
    old = f77_sval[s];
    ga = hi_emit(HI_GADDR, HL_ADDR_TY, -1, -1, 0, name);
    if (off != 0) ga = hi_emit(HI_ADDI, HL_ADDR_TY, ga, -1, off, NULL);
    f77_sval[s] = ga;
    f77_shi[s] = -1;    /* doubles live contiguously in static storage */
    /* A reference made before the binding -- a COMMON member in a
     * dimension bound of the declaration part, INTEGER A(N:M) with M
     * in COMMON -- read the symbol's provisional local slot.  It reads
     * the static now.  (SN713 of FCVS FM711: the extent came from an
     * unset local, which SSA then made nothing at all.) */
    if (old >= 0 && h_kind[old] == HI_ALLOCA) {
        for (j = 0; j < h_ninst; j++) {
            int k;
            k = h_kind[j];
            if (k == HI_NOP || j == ga) continue;
            if (h_src1[j] == old) h_src1[j] = ga;
            if (h_src2[j] == old && ho_src2_is_ref(k)) h_src2[j] = ga;
            if ((k == HI_CALL || k == HI_CALLP) && h_cbase[j] >= 0) {
                int q;
                for (q = 0; q < h_val[j]; q++) if (h_carg[h_cbase[j] + q] == old) h_carg[h_cbase[j] + q] = ga;
            }
        }
    }
}

/* A static object's image, for its initial values: reserved and zeroed
 * in the init pool when first asked for, the object moving from .bss to
 * .data whole.  0 when the pool is full (said). */
static int f77_g_image(int g) {
    int k;
    if (ps_ginit_start[g] >= 0) return 1;
    if (ps_ginit_pool_len + ps_gsize[g] > PS_MAX_INIT_POOL) {
        f77_error("DATA initializer pool overflow");
        return 0;
    }
    ps_ginit_start[g] = ps_ginit_pool_len;
    ps_ginit_count[g] = ps_gsize[g];
    for (k = 0; k < ps_gsize[g]; k++)
        ps_ginit_pool[ps_ginit_pool_len + k] = 0;
    ps_ginit_pool_len = ps_ginit_pool_len + ps_gsize[g];
    return 1;
}

/* Where DATA triple i's value goes in its symbol's storage, and as
 * what: the byte offset (*off), the item's type and INTEGER*2 or
 * LOGICAL*1 width (*sty, *snar), and -- returned -- its bytes. */
static int f77_di_place(int i, int *off, int *sty, int *snar) {
    int s; int esz;
    s = f77_di_sym[i];
    esz = f77_esize(s);
    *sty = f77_sty[s]; *snar = f77_snar[s];
    *off = f77_di_elem[i] * esz;
    if (f77_di_sub[i] > 0) { *off = f77_di_elem[i]; esz = f77_di_sub[i]; }
    if (f77_di_boff[i] >= 0) {
        /* a structure's component (f77_di_add_at) */
        *off = f77_di_boff[i];
        *sty = f77_di_sty[i]; *snar = f77_di_snar[i];
        esz = *sty == TY_CHAR ? f77_di_slen[i] : *snar ? *snar : f77_tysize(*sty);
    }
    return esz;
}

/* DATA triple i's constant as the bytes at p of an item of type sty
 * (snar, esz bytes).  0 when it cannot be that item's (said). */
static int f77_di_encode(int i, unsigned char *p, int sty, int snar, int esz) {
    int k;
    if (f77_di_ty[i] == TY_CHAR) {
        /* A character constant: into a CHARACTER item padded or
         * truncated to its length; into a numeric item (Hollerith
         * data) left-justified, blank-filled. */
        int n;
        n = f77_di_i[i];
        for (k = 0; k < esz; k++)
            p[k] = (k < n) ?
                (unsigned char)lex_strpool[lex_str_off[f77_di_sidx[i]] + k] : ' ';
    } else if (sty == TY_CHAR) {
        f77_error("a CHARACTER item needs a character constant in DATA");
        return 0;
    } else if (f77_di_ty[i] == TY_HEXC) {
        /* the constant's bits, right-justified in the item: zeros
         * on the left of one too short, the leftmost bits of one
         * too long lost (MIL-STD-1753 2.8) */
        if (sty == TY_CPLX || sty == TY_DCPLX) {
            f77_error("a hexadecimal or octal constant cannot initialize a COMPLEX item");
            return 0;
        }
        for (k = 0; k < esz; k++)
            p[k] = k < 8 ? (unsigned char)((f77_di_u[i] >> (k * 8)) & 255) : 0;
    } else if (sty == TY_CPLX) {
        union { float f; unsigned char b[4]; } u;
        u.f = (f77_di_ty[i] == TY_INT) ? (float)f77_di_i[i] : (float)f77_di_d[i];
        for (k = 0; k < 4; k++) p[k] = u.b[k];
        u.f = f77_iscx(f77_di_ty[i]) ? (float)f77_di_d2[i] : 0.0f;
        for (k = 0; k < 4; k++) p[4 + k] = u.b[k];
    } else if (sty == TY_DCPLX) {
        /* each part as its constant's type makes it (f77_cx_part) */
        union { double d; unsigned char b[8]; } u;
        u.d = (f77_di_ty[i] == TY_INT) ? (double)f77_di_i[i] : f77_cx_part(f77_di_d[i], f77_di_ty[i]);
        for (k = 0; k < 8; k++) p[k] = u.b[k];
        u.d = f77_iscx(f77_di_ty[i]) ? f77_di_d2[i] : 0.0;
        for (k = 0; k < 8; k++) p[8 + k] = u.b[k];
    } else if (sty == TY_DOUBLE) {
        union { double d; unsigned char b[8]; } u;
        u.d = (f77_di_ty[i] == TY_INT) ? (double)f77_di_i[i] : f77_di_d[i];
        for (k = 0; k < 8; k++) p[k] = u.b[k];
    } else if (sty == TY_FLOAT) {
        union { float f; unsigned char b[4]; } u;
        u.f = (f77_di_ty[i] == TY_INT) ? (float)f77_di_i[i] : (float)f77_di_d[i];
        for (k = 0; k < 4; k++) p[k] = u.b[k];
    } else {
        int v;
        v = (f77_di_ty[i] == TY_INT) ? f77_di_i[i] : f77_d2i(f77_di_d[i]);
        /* an INTEGER*2 or LOGICAL*1 image is its width: the low bytes,
         * which come first (fort370 issue 10) */
        for (k = 0; k < (snar ? snar : 4); k++)
            p[k] = (unsigned char)((v >> (k * 8)) & 255);
    }
    return 1;
}

/* Does a structure of type dt come into being as something: its
 * ALLOCATABLE components unallocated, its components of default
 * initialization (Fortran 95 4.4.1) what the type says? */
static int f77_dt_starts(int dt) {
    return dt >= 0 && (f77_dt_dfl[dt] != NULL || f77_dt_nalloc(dt) != 0);
}

/* Is s a structure, or an array of them, of a type with default
 * initialization? */
static int f77_dfl_has(int s) {
    return f77_sty[s] == TY_DERIVED && f77_sdt[s] >= 0 && f77_dt_dfl[f77_sdt[s]] != NULL;
}

/* The address of type dt's default image, for f77_dfl_fill: a static
 * object of this file, made when first asked for.  0 when the type has
 * none or it is all zeros, which f77_dfl_fill takes for zeros. */
static int f77_dfl_tmpl(int dt) {
    if (f77_dt_dfl[dt] && !f77_dt_dflg[dt]) {
        int k; int g; char num[16];
        f77_dt_dflg[dt] = "";
        for (k = 0; k < f77_dt_size[dt] && f77_dt_dfl[dt][k] == 0; k++) ;
        if (k < f77_dt_size[dt]) {
            sprintf(num, "%d", dt);
            g = f77_g_add(f77_gpool_name("f77d_", f77_dt_name[dt], "_", num), f77_dt_size[dt]);
            if (f77_g_image(g)) {
                memcpy(ps_ginit_pool + ps_ginit_start[g], f77_dt_dfl[dt], (size_t)f77_dt_size[dt]);
                f77_dt_dflg[dt] = ps_gname[g];
            }
        }
    }
    if (!f77_dt_dfl[dt] || !f77_dt_dflg[dt][0]) return f77_iconst(0);
    return hi_emit(HI_GADDR, HL_ADDR_TY, -1, -1, 0, f77_dt_dflg[dt]);
}

/* The count structures of type dt at addr (count a value) made what
 * they start as.  Nothing where addr is null when the program runs: an
 * absent OPTIONAL dummy, an ALLOCATE that failed under STAT=. */
static void f77_dfl_fill(int addr, int dt, int count) {
    int args[4];
    args[0] = addr; args[1] = f77_dfl_tmpl(dt); args[2] = f77_iconst(f77_dt_size[dt]); args[3] = count;
    f77_call_i("f77_dfl_fill", 4, args);
}

/* A static structure's default initialization: its type's image in each
 * element of the object's own, which DATA and a declaration's value then
 * pour over.  One static only for the unit's internal procedures
 * (f77_shost 1) is each call's, and filled at entry.  0: no room (said). */
static int f77_dfl_static(int s) {
    int dt; int k; int n; int g;
    dt = f77_sdt[s];
    g = f77_sgidx[s];
    if (!f77_dfl_has(s) || g < 0 || f77_shost[s] == 1 || f77_sptr[s] || f77_salloc[s]) return 1;
    for (k = 0; k < f77_dt_size[dt] && f77_dt_dfl[dt][k] == 0; k++) ;
    if (k == f77_dt_size[dt]) return 1;
    if (!f77_g_image(g)) return 0;
    n = f77_sym_nelem(s);
    for (k = 0; k < n; k++)
        memcpy(ps_ginit_pool + ps_ginit_start[g] + f77_sgoff[s] + k * f77_dt_size[dt], f77_dt_dfl[dt], (size_t)f77_dt_size[dt]);
    return 1;
}

/* The elements of an explicit-shape array, counted when the program
 * runs: the product of its extents, none taken for less than 0. */
static int f77_nelem_v(int s) {
    int n; int k;
    if (!f77_adjustable(s)) return f77_iconst(f77_sym_nelem(s));
    n = f77_iconst(1);
    for (k = 0; k < f77_srank[s]; k++) {
        int e;
        e = f77_sextv[s][k] >= 0 ? f77_sextv[s][k] : f77_iconst(f77_sext[s][k]);
        e = f77_select(hi_emit(HI_SGT, TY_INT, e, f77_iconst(0), 0, NULL), e, f77_iconst(0));
        n = hi_emit(HI_MUL, TY_INT, n, e, 0, NULL);
    }
    return n;
}

/* Run once per unit when the declaration part closes: lay out this
 * unit's COMMON members and convert SAVEd locals to statics. */
static void f77_layout_static(void) {
    int i;
    int k;
    int s;
    int blk;
    int sz;
    int boff[F77_MAX_CBLK];

    /* IMPLICIT NONE: every symbol created during the declaration part
     * (dummies included) must have been explicitly typed by now.
     * Names first seen in executable code are caught in f77_sym. */
    if (f77_imp_none) {
        for (s = f77_scope_base; s < f77_nsym; s++) {
            if (f77_styped[s] || f77_sparam[s] || !f77_imp_none_for(f77_sname[s])) continue;
            /* EXTERNAL and INTRINSIC name procedures: a subroutine has no
             * type, and an intrinsic has its own.  An EXTERNAL used as a
             * function needs one, and is checked where it is referenced
             * (f77_need_type).  Refusing them here refused LAPACK's
             * `EXTERNAL XERBLA` and `INTRINSIC ABS` under IMPLICIT NONE. */
            if (f77_sexternal[s] || f77_sintrinsic[s]) continue;
            {
                static char msg[F77_MAX_NAME + 40];
                strcpy(msg, f77_sname[s]);
                strcat(msg, " is not declared (IMPLICIT NONE)");
                f77_error(msg);
            }
            return;
        }
    }

    for (s = f77_scope_base; s < f77_nsym; s++) {
        if (f77_sty[s] == TY_CHAR && f77_slen[s] < 0 && !f77_sarg[s] && !f77_sparam[s] && !f77_sauto[s]) {
            static char msg[F77_MAX_NAME + 48];
            strcpy(msg, f77_sname[s]);
            strcat(msg, ": CHARACTER*(*) is only for dummy arguments and PARAMETERs");
            f77_error(msg);
            return;
        }
    }

    /* Hidden lengths: one trailing INTEGER per CHARACTER dummy, in
     * dummy order; an assumed-length dummy reads its length from it. */
    {
        int nh;
        nh = 0;
        for (i = 0; i < f77_ci_n; i++) {
            s = f77_ci_sym[i];
            if (f77_sty[s] != TY_CHAR) continue;
            if (f77_slen[s] < 0 && !f77_slenx[s]) {     /* not a length it declares */
                if (f77_slenv[s] < 0)
                    f77_slenv[s] = hi_emit(HI_PARAM, TY_INT, -1, -1, f77_unit_nparams + nh, NULL);
                else if (h_val[f77_slenv[s]] != f77_unit_nparams + nh) {
                    /* read in a declaration (f77_char_lenv), before a
                     * CHARACTER dummy ahead of it was declared one */
                    f77_error("LEN of an assumed-length dummy in a declaration before the CHARACTER dummies ahead of it is not supported");
                    return;
                }
            }
            nh = nh + 1;
        }
        if (nh > 0) f77_assign_params(f77_unit_nparams + nh);
    }

    /* Fortran 95 5.5.2: no structure of a type with default initialization
     * is in COMMON (which unit's image would the block be?), 5.5.1: nor
     * in an EQUIVALENCE. */
    for (i = 0; i < f77_cm_n; i++)
        if (f77_dfl_has(f77_cm_sym[i])) {
            f77_error("a structure of a type with default initialization cannot be in COMMON");
            return;
        }
    for (i = 0; i < f77_eq_n; i++)
        if (f77_dfl_has(f77_eq_sa[i]) || f77_dfl_has(f77_eq_sb[i])) {
            f77_error("a structure of a type with default initialization cannot be in an EQUIVALENCE");
            return;
        }

    /* A module's variables (Fortran 90) are a block of their own, laid
     * out as COMMON's, its initial values DATA's; the snapshot tells its
     * users where each is (f77_mod_snapshot, f77_me_bind). */
    if (f77_ukind[f77_cur_unit] == F77_UNIT_MODULE && f77_inline_depth == 0) {
        int mb;
        mb = -1;
        for (s = f77_scope_base; s < f77_nsym; s++) {
            if (f77_sparam[s] || f77_sexternal[s] || f77_sintrinsic[s] || f77_sme[s] >= 0 || f77_slink[s] ||
                f77_scom[s]) continue;
            if (mb < 0) {
                char nm[F77_MAX_NAME + 4];
                sprintf(nm, "M.%s", f77_uname[f77_cur_unit]);
                mb = f77_cblk_find(nm);
            }
            if (f77_cm_n >= F77_MAX_CMEM) { f77_error("too many module variables"); return; }
            f77_cm_sym[f77_cm_n] = s;
            f77_cm_blk[f77_cm_n] = mb;
            f77_cm_n = f77_cm_n + 1;
            f77_scom[s] = 1;
            if (f77_salloc[s]) f77_ssaved[s] = 1;    /* allocated until DEALLOCATE */
        }
    }

    /* A host of internal procedures: its locals they name are static
     * (f77_shost 1) unless their storage or extents are the call's (an
     * automatic array) or it is the FUNCTION's result; those, and its
     * dummies they name, go through its table (2, f77_host_table).  One
     * the program SAVEs is static by that and no f77_shost 1, which says
     * "static, but each call's own": a SAVEd ALLOCATABLE array marked so
     * was deallocated at every RETURN. */
    if (f77_hc_host == f77_cur_unit && f77_inline_depth == 0) {
        for (s = f77_scope_base; s < f77_nsym; s++) {
            if (!f77_hc_has(f77_sname[s]) || f77_sparam[s] || f77_sexternal[s] || f77_sintrinsic[s] ||
                f77_sme[s] >= 0 || f77_slink[s] || f77_scom[s] || f77_sassoc[s]) continue;
            if (f77_sarg[s] || s == f77_result_sym || f77_sauto[s] || f77_adjustable(s)) { f77_shost[s] = 2; continue; }
            /* a RECURSIVE host's local is each call's own: through the
             * table too (a SAVEd one's storage is static all the same) */
            if (f77_urecur[f77_cur_unit]) { f77_shost[s] = 2; continue; }
            if (f77_save_said(s)) continue;
            f77_shost[s] = 1;
            f77_ssaved[s] = 1;
        }
    }

    for (i = 0; i < f77_ncblk; i++) boff[i] = 0;

    for (i = 0; i < f77_cm_n; i++) {
        s = f77_cm_sym[i];
        blk = f77_cm_blk[i];
        if (f77_adjustable(s)) {
            f77_error("adjustable dimensions cannot appear in COMMON");
            return;
        }
        f77_bind_static(s, f77_cblk_name[blk], boff[blk]);
        f77_sgidx[s] = f77_cblk_gidx[blk];
        f77_sgoff[s] = boff[blk];
        if (f77_sty[s] == TY_CHAR && f77_slen[s] < 0) {
            f77_error(f77_slenx[s] ? "a CHARACTER whose length is not a constant cannot be in COMMON" : "an assumed-length CHARACTER cannot be in COMMON");
            return;
        }
        sz = f77_storage_bytes(s);
        boff[blk] = boff[blk] + sz;
    }

    /* EQUIVALENCE groups.  Resolve the pairs, then place each group:
     * on the COMMON block of a member that has one (the block grows
     * to cover the group, and may not be extended backwards), else on
     * a static object of the group's own. */
    if (f77_eq_n > 0) {
        int a; int b; int ra; int rb; int oa; int ob;
        for (s = f77_scope_base; s < f77_nsym; s++) { f77_eq_parent[s] = s; f77_eq_delta[s] = 0; }
        for (i = 0; i < f77_eq_n; i++) {
            a = f77_eq_sa[i]; b = f77_eq_sb[i];
            ra = f77_eq_find(a, &oa);
            rb = f77_eq_find(b, &ob);
            /* addr(b) = addr(a) + oa_i - ob_i */
            if (ra == rb) {
                if (oa + f77_eq_oa[i] - f77_eq_ob[i] != ob) {
                    f77_error("inconsistent EQUIVALENCE");
                    return;
                }
                continue;
            }
            f77_eq_parent[rb] = ra;
            f77_eq_delta[rb] = oa + f77_eq_oa[i] - f77_eq_ob[i] - ob;
        }
        for (i = f77_scope_base; i < f77_nsym; i++) {
            int root; int o; int minoff; int maxend; int csym; int coff; int g; int nm_s;
            char *nm;
            if (f77_eq_parent[i] != i) continue;          /* not a root */
            /* Gather the group's extent and any COMMON member. */
            minoff = 0; maxend = 0; csym = -1; coff = 0; nm_s = 0;
            for (s = f77_scope_base; s < f77_nsym; s++) {
                root = f77_eq_find(s, &o);
                if (root != i) continue;
                nm_s = nm_s + 1;
                if (o < minoff) minoff = o;
                sz = f77_esize(s) * f77_sym_nelem(s);
                if (o + sz > maxend) maxend = o + sz;
                if (f77_scom[s]) {
                    if (csym >= 0 && f77_sgidx[csym] != f77_sgidx[s]) {
                        f77_error("EQUIVALENCE joins two COMMON blocks");
                        return;
                    }
                    if (csym < 0 || f77_sgoff[s] - o < coff) { csym = s; coff = f77_sgoff[s] - o; }
                }
            }
            if (nm_s < 2) continue;                        /* a lone symbol */
            if (csym >= 0) {
                /* coff: block offset of the group origin (offset 0). */
                g = f77_sgidx[csym];
                if (coff + minoff < 0) {
                    f77_error("EQUIVALENCE extends a COMMON block backwards");
                    return;
                }
                for (s = f77_scope_base; s < f77_nsym; s++) {
                    root = f77_eq_find(s, &o);
                    if (root != i) continue;
                    if (f77_scom[s]) {
                        if (f77_sgoff[s] != coff + o) { f77_error("inconsistent EQUIVALENCE in COMMON"); return; }
                        continue;
                    }
                    f77_bind_static(s, ps_gname[g], coff + o);
                    f77_sgidx[s] = g;
                    f77_sgoff[s] = coff + o;
                }
                for (k = 0; k < f77_ncblk; k++) {
                    if (f77_cblk_gidx[k] == g && coff + maxend > boff[k]) boff[k] = coff + maxend;
                }
            } else {
                g = f77_static_obj("f77e_", f77_sname[i], maxend - minoff, &nm);
                for (s = f77_scope_base; s < f77_nsym; s++) {
                    root = f77_eq_find(s, &o);
                    if (root != i) continue;
                    f77_bind_static(s, nm, o - minoff);
                    f77_sgidx[s] = g;
                    f77_sgoff[s] = o - minoff;
                }
            }
        }
    }

    for (i = 0; i < f77_ncblk; i++) {
        if (boff[i] > ps_gsize[f77_cblk_gidx[i]])
            ps_gsize[f77_cblk_gidx[i]] = boff[i];
    }

    if (f77_save_all) {
        for (s = f77_scope_base; s < f77_nsym; s++) f77_ssaved[s] = 1;
    }
    for (i = 0; i < f77_sv_n; i++) {
        s = f77_sv_sym[i];
        if (f77_ukind[f77_cur_unit] != F77_UNIT_MODULE && f77_inline_depth == 0 && f77_sme[s] < 0 && !f77_sassoc[s]) {
            char m[F77_MAX_NAME + 80];
            m[0] = 0;
            if (f77_sarg[s]) sprintf(m, "%s is a dummy argument, which cannot be SAVEd", f77_sname[s]);
            else if (f77_scom[s]) sprintf(m, "%s is in COMMON: SAVE /block/ saves it", f77_sname[s]);
            if (m[0]) { f77_error(m); return; }
        }
        f77_ssaved[s] = 1;
    }
    /* A main program's arrays are static, SAVEd or not, as FORTRAN H
     * kept them: the unit runs once and is never inlined, so static
     * storage is indistinguishable from a frame.  On the stack,
     * INTEGER A(30000) (120 KB) ran past the linker's 64 KB default
     * and faulted on its first store; f77_realloc_sym gives it only a
     * placeholder word.  (A subprogram's arrays stay on the stack: one with a
     * static could not be spliced in, f77_unosplice.) */
    if (f77_ukind[f77_cur_unit] == F77_UNIT_PROGRAM) {
        for (s = f77_scope_base; s < f77_nsym; s++) {
            if (f77_srank[s] > 0 && !f77_sarg[s] && !f77_scom[s])
                f77_ssaved[s] = 1;
        }
    }
    /* And any other local of more than 64 KB is static, as gfortran
     * makes it (-fmax-stack-var-size): on the 1 MB stack a subroutine's
     * REAL A(2000000) faulted on its first store, and so did a main
     * program's CHARACTER*(2**24) scalar, where gfortran's builds ran.
     * F77 17.3 leaves an unsaved local undefined at RETURN, so one copy
     * is all a call can tell.  Not in a RECURSIVE unit, where each call's
     * must be its own, nor an automatic object or one whose structures
     * are initialized at every call; a unit with such an array is never
     * spliced into a caller (f77_scan_big_array; a CHARACTER statement
     * stops the splice already), so the copy is this unit's. */
    if (f77_ukind[f77_cur_unit] != F77_UNIT_MODULE && !f77_urecur[f77_cur_unit] && f77_inline_depth == 0) {
        for (s = f77_scope_base; s < f77_nsym; s++) {
            if (f77_sarg[s] || f77_scom[s] || f77_salloc[s] || f77_sptr[s]) continue;
            if (f77_sauto[s] || f77_adjustable(s) || s == f77_result_sym || f77_dfl_has(s)) continue;
            if (f77_sparam[s] || f77_sme[s] >= 0 || f77_sassoc[s]) continue;
            if (f77_storage_bytes(s) > 65536) f77_ssaved[s] = 1;
        }
    }

    for (s = f77_scope_base; s < f77_nsym; s++) {
        if (!f77_ssaved[s]) continue;
        if (f77_sarg[s] || f77_scom[s] || s == f77_result_sym) continue;
        if (f77_sgidx[s] >= 0) continue;          /* placed by EQUIVALENCE */
        if (f77_adjustable(s)) {
            f77_error("adjustable dimensions cannot be SAVEd");
            return;
        }
        {
            char *nm;
            f77_sgidx[s] = f77_static_obj("f77s_", f77_sname[s],
                                          f77_storage_bytes(s), &nm);
            f77_bind_static(s, nm, 0);
        }
    }

    /* An ALLOCATABLE is in no EQUIVALENCE and has no DATA (F90 5.5.1,
     * 5.2.10): its slot is a descriptor, which either would read as the
     * array.  It starts unallocated: a static one is zero already, a frame
     * one is zeroed here, in the entry block. */
    for (i = 0; i < f77_eq_n; i++) {
        if (f77_salloc[f77_eq_sa[i]] || f77_salloc[f77_eq_sb[i]]) {
            f77_error("an ALLOCATABLE array cannot be in an EQUIVALENCE");
            return;
        }
    }
    for (i = 0; i < f77_di_n; i++) {
        if (f77_di_sym[i] >= f77_scope_base && f77_salloc[f77_di_sym[i]]) {
            f77_error("an ALLOCATABLE array cannot be given DATA");
            return;
        }
    }
    for (s = f77_scope_base; s < f77_nsym; s++) {
        if (f77_salloc[s] && f77_scom[s] && !f77_ssaved[s]) { f77_error("an ALLOCATABLE array cannot be in COMMON"); return; }
        if (f77_sptr[s] && !f77_ssaved[s] && !f77_sarg[s] && !f77_scom[s]) {
            /* a frame POINTER starts disassociated (F90 leaves it
             * undefined; ASSOCIATED of it then says no) */
            hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, f77_sval[s], -1, 0, NULL), f77_iconst(0), 0, NULL);
            continue;
        }
        if (!f77_salloc[s] || f77_ssaved[s] || f77_sarg[s]) continue;
        hi_emit(HI_STORE, TY_INT, f77_desc_at(s, 0), f77_iconst(0), 0, NULL);
    }
    /* automatic arrays: their storage, by the extents just computed */
    for (s = f77_scope_base; s < f77_nsym; s++) {
        int n;
        int args[3];
        if (!f77_sauto[s]) continue;
        if (f77_sty[s] == TY_CHAR && f77_slen[s] < 0 && (f77_salloc[s] || f77_sptr[s])) {
            f77_error("an ALLOCATABLE or POINTER CHARACTER's length must be a constant");
            return;
        }
        if (f77_sarg[s] || f77_salloc[s]) { f77_sauto[s] = 0; continue; }
        if (f77_scom[s] || f77_ssaved[s] || f77_sgidx[s] >= 0) {
            f77_error("an automatic object cannot be in COMMON, SAVEd, initialized, or in an EQUIVALENCE");
            return;
        }
        n = hi_emit(HI_MUL, TY_INT, f77_sty[s] == TY_CHAR && f77_slen[s] < 0 ? f77_slenv[s] : f77_iconst(f77_esize(s)),
                    f77_nelem_v(s), 0, NULL);
        args[0] = f77_iconst(0); args[1] = n; args[2] = f77_iconst(0);
        f77_sval[s] = f77_call_i("f77_allocate", 3, args);
    }

    /* default initialization first, under them: the unit's own statics,
     * a module's variables (its users' names for them are in f77_scom
     * too, and none of theirs to fill) */
    for (s = f77_scope_base; s < f77_nsym; s++)
        if (!f77_scom[s] && !f77_sarg[s] && s != f77_result_sym && !f77_dfl_static(s)) return;
    if (f77_ukind[f77_cur_unit] == F77_UNIT_MODULE && f77_inline_depth == 0)
        for (i = 0; i < f77_cm_n; i++) if (!f77_dfl_static(f77_cm_sym[i])) return;

    /* Pour DATA values into the init pool, now that every DATA'd
     * variable is a static object of known size.  A touched object
     * moves from .bss to .data whole: its image is reserved and
     * zeroed first, then each triple lands at element*size.  The bytes
     * DATA gives are marked: a byte given twice is an item given two
     * values, by two DATA statements or through an EQUIVALENCE, which
     * the standard forbids -- gfortran keeps the first and f77 kept the
     * last.  The marks go when the unit's are poured. */
    for (i = 0; i < f77_di_n; i++) {
        int g;
        int esz;
        int off;
        int sty; int snar;
        s = f77_di_sym[i];
        g = f77_sgidx[s];
        if (g < 0) continue;            /* parse already errored */
        if (!f77_g_image(g)) return;
        esz = f77_di_place(i, &off, &sty, &snar);
        {
            /* and inside the variable: DATA (A(I:I), I = 0, 0) of a
             * CHARACTER*1 A put its character before A, in the image
             * and past the compiler's own buffer */
            int tot; int k;
            tot = f77_esize(s);
            for (k = 0; k < f77_srank[s]; k++) tot = tot * f77_sext[s][k];
            if (off < 0 || off + esz > tot) {
                char m[F77_MAX_NAME + 60];
                sprintf(m, "%s: DATA for a subscript or substring outside the variable", f77_sname[s]);
                f77_error(m);
                return;
            }
        }
        if (f77_di_boff[i] < 0) {
            int b; int at;
            at = ps_ginit_start[g] + f77_sgoff[s] + off;
            for (b = 0; b < esz; b++) {
                if (f77_di_mark[at + b]) {
                    char m[F77_MAX_NAME + 60];
                    sprintf(m, "%s is given an initial value twice", f77_sname[s]);
                    f77_error(m);
                    f77_di_unmark(i);
                    return;
                }
            }
            memset(f77_di_mark + at, 1, (size_t)esz);
        }
        if (!f77_di_encode(i, ps_ginit_pool + ps_ginit_start[g] + f77_sgoff[s] + off, sty, snar, esz)) { f77_di_unmark(i + 1); return; }
    }
    f77_di_unmark(f77_di_n);
}

/* Does s name a scalar variable: what a DO variable and a FORALL index
 * are? */
static int f77_scalar_var(int s) {
    return f77_srank[s] == 0 && !f77_sparam[s] && !f77_sparr[s] && !f77_sexternal[s] && !f77_sintrinsic[s] &&
           (f77_sme[s] < 0 || f77_me_kind[f77_sme[s]] == F77_ME_VAR || f77_me_kind[f77_sme[s]] == F77_ME_HVAR);
}

/* Is the value a constant zero of type ty (INTEGER, REAL, DOUBLE
 * PRECISION), of either sign? */
static int f77_const_zero(int v, int hi, int ty) {
    if (h_kind[v] != HI_ICONST) return 0;
    if (ty == TY_INT) return h_val[v] == 0;
    if (ty == TY_FLOAT) return (h_val[v] & 0x7FFFFFFF) == 0;
    return h_val[v] == 0 && h_kind[hi] == HI_ICONST && (h_val[hi] & 0x7FFFFFFF) == 0;
}

/* One of a loop control's first value, limit and step, in the DO
 * variable's type vty: 0, said, when it is not one.  ac: an array
 * constructor's, which are INTEGER (F90 R436-R438). */
static int f77_do_operand(int vty, int ac, int *v, int *hi, int *nonint) {
    int e; int ty; int nerr0;
    nerr0 = f77_nerr;
    e = f77_expr();
    if (f77_nerr != nerr0) return 0;
    ty = ex_ty;
    *hi = ex_hi;
    if (ex_log || (ty != TY_INT && (ac || (ty != TY_FLOAT && ty != TY_DOUBLE)))) {
        f77_error(ac ? "an array constructor's implied DO has INTEGER expressions for its first value, limit and step"
                     : "a loop control's first value, limit and step are INTEGER, REAL or DOUBLE PRECISION expressions");
        return 0;
    }
    if (ty != TY_INT) *nonint = 1;
    *v = f77_cvt(e, hi, ty, vty);
    return 1;
}

/* A loop control `V = e1, e2 [, e3]`, the scanner at V: the DO
 * statement's and the implied DO's of an I/O list (F77 11.10.3) or of
 * an array constructor.  e1, e2 and e3 are evaluated and converted to
 * V's type, V becomes e1, and the iteration count INT((e2 - e1 + e3) /
 * e3) is returned as an INTEGER value -- it counts down, and the loop
 * runs while it is positive.  -1, said, when it is not a loop control.
 * *var is V, *step and *step_hi e3 in V's type, for f77_do_tail.
 *
 * keep is given for an array constructor's: its variable is the implied
 * DO's own (F90 14.1.3) and INTEGER, and the scoping unit's variable of
 * that name has its value again afterwards -- *keep is the slot that
 * value waits in.  Otherwise V is the unit's variable, and INTEGER,
 * REAL or DOUBLE PRECISION. */
/* A DO variable is not changed inside its loop (F77 11.10.5, F90
 * 8.1.4.4.2): by an assignment, a READ, or another DO or implied DO.
 * (Through an argument or COMMON it is not seen.) */
static void f77_do_var_chk(int s) {
    int k;
    char m[96];
    for (k = f77_ctl_base; k < ctl_n; k++)
        if (ctl_kind[k] == F77_CTL_DO && ctl_var[k] == s) {
            sprintf(m, "%s cannot be changed inside the DO loop it controls", f77_sname[s]);
            f77_error(m);
            return;
        }
}

static int f77_do_control(int *var, int *step, int *step_hi, int *keep) {
    int s; int vty; int nerr0; int nonint;
    int m1, m2, m3;
    int m1hi, m2hi, m3hi;
    int t;
    nerr0 = f77_nerr;
    if (lx_t != T_NAME) { f77_error(F77_DO_SYNTAX); return -1; }
    s = f77_sym(lex_name);
    if (!keep) f77_do_var_chk(s);
    if (f77_nerr != nerr0) return -1;
    f77_tok();
    if (lx_t != T_ASSIGN) { f77_error(F77_DO_SYNTAX); return -1; }
    f77_tok();
    vty = f77_sty[s];
    if (!f77_scalar_var(s) || f77_slog[s] || (vty != TY_INT && (keep || (vty != TY_FLOAT && vty != TY_DOUBLE)))) {
        f77_error(keep ? "an array constructor's implied-DO variable is a scalar INTEGER variable"
                       : "a DO variable is a scalar INTEGER, REAL or DOUBLE PRECISION variable");
        return -1;
    }
    if (f77_sptr[s]) { f77_error("a POINTER as a DO variable is not supported"); return -1; }

    nonint = 0;
    if (!f77_do_operand(vty, keep != 0, &m1, &m1hi, &nonint)) return -1;
    if (lx_t != T_COMMA) { f77_error(F77_DO_SYNTAX); return -1; }
    f77_tok();
    if (!f77_do_operand(vty, keep != 0, &m2, &m2hi, &nonint)) return -1;
    m3hi = 0;
    if (lx_t == T_COMMA) {
        f77_tok();
        if (!f77_do_operand(vty, keep != 0, &m3, &m3hi, &nonint)) return -1;
    } else {
        m3 = (vty == TY_FLOAT) ? f77_rconst(1.0) :
             (vty == TY_DOUBLE) ? f77_dconst(1.0, &m3hi) : f77_iconst(1);
    }
    if (f77_const_zero(m3, m3hi, vty)) { f77_error(F77_DO_ZERO); return -1; }
    if (vty != TY_INT || nonint) f77_deleted("a DO variable or a loop control expression that is not INTEGER");

    if (keep) {
        int old;
        *keep = f77_int_temp();
        old = f77_load_sym(s);
        hi_emit(HI_STORE, TY_INT, *keep, old, 0, NULL);
    }
    /* Through the symbol's own store: a DOUBLE DO variable lives
     * in split lo/hi slots, and a hand-rolled ADDI+4 store left
     * the promoted hi slot stale (FM719 test 14 summed garbage). */
    f77_store_sym_val(s, m1, vty, m1hi);

    if (vty == TY_FLOAT) {
        t = hi_emit(HI_FSUB, TY_FLOAT, m2, m1, 0, NULL);
        t = hi_emit(HI_FADD, TY_FLOAT, t, m3, 0, NULL);
        t = hi_emit(HI_FDIV, TY_FLOAT, t, m3, 0, NULL);
        t = hi_emit(HI_FCVT_FtoI, TY_INT, t, -1, 0, NULL);
    } else if (vty == TY_DOUBLE) {
        int thi;
        t = f77_fp64_call2("__fp64_sub", m2, m2hi, m1, m1hi, &thi);
        t = f77_fp64_call2("__fp64_add", t, thi, m3, m3hi, &thi);
        t = f77_fp64_call2("__fp64_div", t, thi, m3, m3hi, &thi);
        t = f77_cvt(t, &thi, TY_DOUBLE, TY_INT);
    } else {
        t = hi_emit(HI_SUB, TY_INT, m2, m1, 0, NULL);
        t = hi_emit(HI_ADD, TY_INT, t, m3, 0, NULL);
        t = hi_emit(HI_DIV, TY_INT, t, m3, 0, NULL);
    }
    *var = s;
    *step = m3;
    *step_hi = m3hi;
    return t;
}

/* A counted loop's head: the count in a slot of its own, tested before
 * the first pass.  The slot; the body's block is current. */
static int f77_do_head(int count, int *b_test, int *b_body, int *b_exit) {
    int trip; int c;
    trip = f77_int_temp();
    hi_emit(HI_STORE, TY_INT, trip, count, 0, NULL);
    *b_test = hir_new_block();
    *b_body = hir_new_block();
    *b_exit = hir_new_block();
    f77_goto_blk(*b_test);
    f77_begin_blk(*b_test);
    c = hi_emit(HI_LOAD, TY_INT, trip, -1, 0, NULL);
    c = hi_emit(HI_SGT, TY_INT, c, f77_iconst(0), 0, NULL);
    hi_emit(HI_BRC, TY_VOID, c, *b_body, *b_exit, NULL);
    f77_cur_blk_live = 0;
    f77_begin_blk(*b_body);
    return trip;
}

/* And its end: V steps, the count drops, and the body runs again while
 * it is positive; the exit's block is current. */
static void f77_do_tail(int s, int step, int step_hi, int trip, int b_body, int b_exit) {
    if (f77_cur_blk_live) {
        int v; int hi; int t;
        v = f77_load_sym(s);
        hi = ex_hi;
        if (f77_sty[s] == TY_FLOAT) v = hi_emit(HI_FADD, TY_FLOAT, v, step, 0, NULL);
        else if (f77_sty[s] == TY_DOUBLE) v = f77_fp64_call2("__fp64_add", v, hi, step, step_hi, &hi);
        else v = hi_emit(HI_ADD, TY_INT, v, step, 0, NULL);
        f77_store_sym_val(s, v, f77_sty[s], hi);
        t = hi_emit(HI_LOAD, TY_INT, trip, -1, 0, NULL);
        t = hi_emit(HI_ADDI, TY_INT, t, -1, -1, NULL);
        hi_emit(HI_STORE, TY_INT, trip, t, 0, NULL);
        /* Rotated back edge: test the freshly decremented trip
         * here and branch straight to the body; the header test
         * still guards the zero-trip entry.  The scalar-double
         * gate that once protected fp64-phi loops is gone:
         * live-range splitting (licm_split) frees the registers
         * those loops needed, and rotated double loops now win
         * too (mandel 35.2M -> 28.4M with ZERO spills). */
        v = hi_emit(HI_SGT, TY_INT, t, f77_iconst(0), 0, NULL);
        hi_emit(HI_BRC, TY_VOID, v, b_body, b_exit, NULL);
    }
    f77_cur_blk_live = 0;
    f77_begin_blk(b_exit);
}

static void f77_do_uncounted(int lab, int forever);
static void f77_open_do(void) {
    int lab;
    int s;
    int step, step_hi;
    int count;

    f77_scan_from(f77_do_body);
    /* fort370: without a label the loop ends at END DO (MIL-STD-1753,
     * 1978), its label -1, which no statement carries */
    lab = -1;
    if (lx_t == T_ICON) {
        lab = lex_ival;
        f77_tok();
        if (lx_t == T_COMMA) f77_tok();      /* DO 20, I = ... is accepted */
    }
    count = f77_do_control(&s, &step, &step_hi, 0);
    if (count < 0) { f77_do_uncounted(lab, 1); return; }    /* said; its END DO still has a DO */
    if (ctl_n >= F77_MAX_CTL) { f77_error("control nesting too deep"); return; }
    ctl_kind[ctl_n] = F77_CTL_DO;
    ctl_label[ctl_n] = lab;
    ctl_var[ctl_n] = s;
    ctl_step[ctl_n] = step;
    ctl_stephi[ctl_n] = step_hi;
    ctl_trip[ctl_n] = f77_do_head(count, &ctl_test[ctl_n], &ctl_body[ctl_n], &ctl_exit[ctl_n]);
    ctl_cont[ctl_n] = -1;
    ctl_lab0[ctl_n] = f77_nlabel;
    ctl_n = ctl_n + 1;
}

/* Close the innermost DO: the step and the trip count, or for a DO
 * WHILE (ctl_var -1) back to its test. */
static void f77_close_top_do(void) {
    int s;
    {
        ctl_n = ctl_n - 1;
        s = ctl_var[ctl_n];
        if (s < 0) {
            if (f77_cur_blk_live) hi_emit(HI_BR, TY_VOID, -1, -1, ctl_test[ctl_n], NULL);
            f77_cur_blk_live = 0;
            f77_begin_blk(ctl_exit[ctl_n]);
            return;
        }
        if (ctl_cont[ctl_n] >= 0) {         /* a CYCLE came here: the step is its block */
            f77_goto_blk(ctl_cont[ctl_n]);
            f77_begin_blk(ctl_cont[ctl_n]);
        }
        f77_do_tail(s, ctl_step[ctl_n], ctl_stephi[ctl_n], ctl_trip[ctl_n], ctl_body[ctl_n], ctl_exit[ctl_n]);
    }
}

/* Close every DO whose terminal label is the one just executed. */
static char *f77_name_tail(int off);
static void f77_cname_match(int k, char *nm, char *what);
static void f77_cname_match_opt(int k, char *nm, char *what);
static void f77_close_do(int lab) {
    while (ctl_n > f77_ctl_base && ctl_kind[ctl_n - 1] == F77_CTL_DO &&
           ctl_label[ctl_n - 1] == lab) {
        /* A named DO ends in END DO and its name, labelled or not
         * (gfortran: "requires matching ENDDO name"). */
        if (ctl_name[ctl_n - 1][0]) {
            char *nm;
            nm = f77_starts("ENDDO") ? f77_name_tail(5) : 0;
            f77_cname_match(ctl_n - 1, nm ? nm : "", "the end of a named DO");
        }
        f77_close_top_do();
    }
}

/* fort370: DO [label [,]] WHILE (e), MIL-STD-1753's: the test block
 * evaluates e and enters the body or leaves; the loop's end, its label
 * or END DO, goes back to the test.  forever: Fortran 90's DO [label]
 * with no control, whose test block goes straight to the body (b_exit is
 * reached by EXIT alone). */
static void f77_open_dowhile(int forever) {
    int lab;
    f77_scan_from(2);
    lab = -1;
    if (lx_t == T_ICON) {
        lab = lex_ival;
        f77_tok();
        if (lx_t == T_COMMA) f77_tok();
    }
    if (!forever) f77_tok();                 /* WHILE */
    f77_do_uncounted(lab, forever);
}

/* The loop without a count, ending at lab: at the scanner the (e) of DO
 * WHILE, or forever. */
static void f77_do_uncounted(int lab, int forever) {
    int b_test;
    int b_body;
    int b_exit;
    int c;
    b_test = hir_new_block();
    b_body = hir_new_block();
    b_exit = hir_new_block();
    f77_goto_blk(b_test);
    f77_begin_blk(b_test);
    if (forever) hi_emit(HI_BR, TY_VOID, -1, -1, b_body, NULL);
    else {
        c = f77_expr();
        if (ex_ty != TY_INT || !ex_log) f77_error("DO WHILE needs a logical expression");
        hi_emit(HI_BRC, TY_VOID, c, b_body, b_exit, NULL);
    }
    f77_cur_blk_live = 0;
    f77_begin_blk(b_body);
    if (ctl_n >= F77_MAX_CTL) { f77_error("control nesting too deep"); return; }
    ctl_kind[ctl_n] = F77_CTL_DO;
    ctl_label[ctl_n] = lab;
    ctl_var[ctl_n] = -1;
    ctl_test[ctl_n] = b_test;
    ctl_body[ctl_n] = b_body;
    ctl_exit[ctl_n] = b_exit;
    ctl_cont[ctl_n] = -1;
    ctl_lab0[ctl_n] = f77_nlabel;
    ctl_n = ctl_n + 1;
}

/* STAT= of ALLOCATE or DEALLOCATE: an INTEGER variable or element; lx_t
 * past the '='.  Its address, or -1. */
static int f77_stat_target(void) {
    int s;
    if (lx_t != T_NAME) { f77_error("STAT= needs an INTEGER variable"); return -1; }
    s = f77_sym(lex_name);
    if (f77_sty[s] != TY_INT || f77_slog[s] || f77_sparam[s]) { f77_error("STAT= needs an INTEGER variable"); return -1; }
    f77_tok();
    f77_sstored[s] = 1;
    if (lx_t == T_LP && f77_srank[s] > 0) { f77_tok(); return f77_subscript_addr(s); }
    if (f77_srank[s] > 0) { f77_error("STAT= needs a scalar"); return -1; }
    return f77_sval[s];
}

/* n, or 0 once STAT= (at statp, or -1) holds an error: the objects after
 * the one that failed are left alone, their components with them. */
static int f77_unless_stat(int statp, int n) {
    if (statp < 0) return n;
    return hi_emit(HI_MUL, TY_INT, n, hi_emit(HI_SEQ, TY_INT, hi_emit(HI_LOAD, TY_INT, statp, -1, 0, NULL), f77_iconst(0), 0, NULL), 0, NULL);
}

/* ALLOCATE (A(lo:hi, n), ... [, STAT=v]) and DEALLOCATE (A, ... [, STAT=v])
 * (Fortran 90).  Every bound is evaluated, in order, before any storage is
 * taken (STAT= may come last); a lower bound left out is 1.  ALLOCATE
 * writes the new bounds only where the storage was taken: one already
 * allocated, or out of memory, under STAT= keeps its old descriptor. */
#define F77_MAX_ALLOBJ 32
/* A pointer object at the scanner -- a POINTER variable, or a designator
 * whose last component is a POINTER (N%NEXT) -- the scanner past it: a
 * symbol whose slot (its value) is the pointer's, or -1 (said). */
static int f77_ptr_alloc_ok;          /* ALLOCATE and DEALLOCATE: an ALLOCATABLE component will do */
static int f77_ptr_object(void) {
    int s;
    if (lx_t != T_NAME) { f77_error("expected a POINTER"); return -1; }
    s = f77_sym(lex_name);
    f77_tok();
    if (f77_sty[s] == TY_DERIVED && f77_desig_follows()) {
        if (f77_sptr[s] && f77_srank[s] == 0) s = f77_ptr_deref(s);
        s = f77_dt_desig(s);
    }
    if (!f77_sptr[s]) { f77_error("expected a POINTER"); return -1; }
    if (f77_scalc[s] && !f77_ptr_alloc_ok) { f77_error("an ALLOCATABLE component is no POINTER"); return -1; }
    f77_sstored[s] = 1;
    return s;
}

/* The address of a POINTER's slot, or of its descriptor (an ADDI: what
 * the descriptor guard lets a use be). */
static int f77_ptr_slot(int ps) { return hi_emit(HI_ADDI, HL_ADDR_TY, f77_sval[ps], -1, 0, NULL); }

/* Make array POINTER ps's descriptor describe base, extents ext[] with
 * strides st[] (elements), lower bounds lo[]. */
static void f77_ptr_desc_set(int ps, int base, int *ext, int *st, int *lo) {
    int k; int r; int d;
    r = f77_srank[ps];
    d = f77_ptr_slot(ps);
    hi_emit(HI_STORE, TY_INT, d, base, 0, NULL);
    for (k = 0; k < r; k++) {
        hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, d, -1, 4 + 8 * k, NULL), ext[k], 0, NULL);
        hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, d, -1, 8 + 8 * k, NULL), st[k], 0, NULL);
        hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, d, -1, 4 + 8 * r + 4 * k, NULL), lo[k], 0, NULL);
    }
}

/* Is a pointer of ps's kind able to point to symbol t's?  The type and
 * kind, a CHARACTER length, a structure's type (F90 7.5.2). */
static int f77_ptr_type_ok(int ps, int t) {
    if (f77_sty[ps] != f77_sty[t] || f77_slog[ps] != f77_slog[t] || f77_snar[ps] != f77_snar[t] ||
        (f77_sty[ps] == TY_DERIVED && f77_sdt[ps] != f77_sdt[t]) ||
        (f77_sty[ps] == TY_CHAR && f77_slen[ps] >= 0 && f77_slen[t] >= 0 && f77_slen[ps] != f77_slen[t])) {
        f77_error("a pointer's target is of its type and kind");
        return 0;
    }
    return 1;
}

/* What ALLOCATE made of object s, count structures at r, starts as its
 * type says (f77_dt_starts). */
static void f77_alloc_starts(int s, int r, int count) {
    if (f77_sty[s] == TY_DERIVED && f77_dt_starts(f77_sdt[s])) f77_dfl_fill(r, f77_sdt[s], count);
}
static int f77_alloc_count(int s);
static void f77_dta_free_at(int addr, int dt, int count);

static void f77_stmt_allocate(int skip, int alloc) {
    int obj[F77_MAX_ALLOBJ];
    int isptr[F77_MAX_ALLOBJ];
    int lo[F77_MAX_ALLOBJ][F77_MAX_RANK];
    int ext[F77_MAX_ALLOBJ][F77_MAX_RANK];
    int nobj;
    int statp;
    int i;
    int k;
    f77_scan_from(skip);
    if (lx_t != T_LP) { f77_error(alloc ? "ALLOCATE needs (objects)" : "DEALLOCATE needs (objects)"); return; }
    f77_tok();
    nobj = 0;
    statp = -1;
    for (;;) {
        int s;
        if (lx_t != T_NAME) { f77_error("expected an ALLOCATABLE array"); return; }
        if (strcmp(lex_name, "STAT") == 0 && lx_rp < lx_rpe && *lx_rp == '=') {
            f77_tok();
            f77_tok();
            statp = f77_stat_target();
            if (statp < 0) return;
        } else {
            s = f77_sym_find(lex_name);
            if (nobj >= F77_MAX_ALLOBJ) { f77_error("too many objects in one ALLOCATE"); return; }
            isptr[nobj] = 0;
            if (s >= 0 && f77_sty[s] == TY_DERIVED && f77_salloc[s] && !f77_sptr[s]) {
                /* an ALLOCATABLE array of structures: itself, unless a
                 * component is named (D(2)%P) */
                int at;
                at = (int)(lx_rp - lx_stmt);
                if (at < lx_stmt_len && lx_stmt[at] == '(') at = f77_match_paren(at);
                if (!(at < lx_stmt_len && lx_stmt[at] == '%')) s = -2 - s;
            }
            if (s <= -2) {
                s = -2 - s;
                f77_tok();
            } else if (s >= 0 && (f77_sptr[s] || f77_sty[s] == TY_DERIVED)) {
                /* a POINTER, or a designator's POINTER or ALLOCATABLE component */
                f77_ptr_alloc_ok = 1;
                s = f77_ptr_object();
                f77_ptr_alloc_ok = 0;
                if (s < 0) return;
                isptr[nobj] = 1;
            } else {
                if (s < 0 || !f77_salloc[s]) { f77_error("ALLOCATE and DEALLOCATE need ALLOCATABLE arrays or POINTERs"); return; }
                f77_tok();
            }
            obj[nobj] = s;
            if (alloc && isptr[nobj] && f77_srank[s] == 0) {
                if (lx_t == T_LP) { f77_error("a scalar POINTER is allocated without bounds"); return; }
            } else if (alloc) {
                if (lx_t != T_LP) { f77_error("ALLOCATE needs the array's bounds"); return; }
                f77_tok();
                for (k = 0; ; k++) {
                    int a;
                    int b;
                    if (k >= f77_srank[s]) { f77_error("wrong number of bounds in ALLOCATE"); return; }
                    a = f77_expr();
                    a = f77_cvt(a, &ex_hi, ex_ty, TY_INT);
                    if (lx_t == T_COLON) {
                        f77_tok();
                        b = f77_expr();
                        b = f77_cvt(b, &ex_hi, ex_ty, TY_INT);
                    } else {
                        b = a;
                        a = f77_iconst(1);
                    }
                    lo[nobj][k] = a;
                    /* the extent, MAX(hi - lo + 1, 0) */
                    b = hi_emit(HI_SUB, TY_INT, b, a, 0, NULL);
                    b = hi_emit(HI_ADDI, TY_INT, b, -1, 1, NULL);
                    ext[nobj][k] = f77_select(hi_emit(HI_SGT, TY_INT, b, f77_iconst(0), 0, NULL), b, f77_iconst(0));
                    if (lx_t != T_COMMA) break;
                    f77_tok();
                }
                if (k + 1 != f77_srank[s]) { f77_error("wrong number of bounds in ALLOCATE"); return; }
                if (lx_t != T_RP) { f77_error("expected ) after the bounds"); return; }
                f77_tok();
            }
            nobj = nobj + 1;
        }
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
    if (lx_t != T_RP) { f77_error("expected ) after the ALLOCATE list"); return; }
    f77_tok();
    if (lx_t != T_EOF) { f77_error("unexpected text after the statement"); return; }
    if (statp >= 0) hi_emit(HI_STORE, TY_INT, statp, f77_iconst(0), 0, NULL);     /* the first error's, else 0 */
    for (i = 0; i < nobj; i++) {
        int s;
        int args[3];
        int cur;
        int r;
        s = obj[i];
        f77_sstored[s] = 1;
        if (isptr[i]) {
            /* a POINTER: new storage, whatever it pointed to; its
             * DEALLOCATE frees its target and disassociates it */
            int slot;
            slot = f77_ptr_slot(s);
            cur = hi_emit(HI_LOAD, TY_INT, slot, -1, 0, NULL);
            if (alloc) {
                int n; int st[F77_MAX_RANK];
                n = f77_iconst(1);
                for (k = 0; k < f77_srank[s]; k++) {
                    st[k] = n;
                    n = hi_emit(HI_MUL, TY_INT, n, ext[i][k], 0, NULL);
                }
                /* an ALLOCATABLE component already allocated is refused
                 * (or, under STAT=, left as it was) */
                args[0] = f77_scalc[s] ? cur : f77_iconst(0);
                args[1] = hi_emit(HI_MUL, TY_INT, n, f77_iconst(f77_esize(s)), 0, NULL);
                args[2] = statp >= 0 ? statp : f77_iconst(0);
                r = f77_call_i("f77_allocate", 3, args);
                if (f77_scalc[s]) n = hi_emit(HI_MUL, TY_INT, n, hi_emit(HI_SNE, TY_INT, r, cur, 0, NULL), 0, NULL);
                f77_alloc_starts(s, r, n);
                if (f77_srank[s] == 0) hi_emit(HI_STORE, TY_INT, slot, r, 0, NULL);
                else if (f77_scalc[s]) {
                    int changed; int e2[F77_MAX_RANK]; int s2[F77_MAX_RANK]; int l2[F77_MAX_RANK]; int r2;
                    r2 = f77_srank[s];
                    changed = hi_emit(HI_SNE, TY_INT, r, cur, 0, NULL);
                    for (k = 0; k < r2; k++) {
                        e2[k] = f77_select(changed, ext[i][k], hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, slot, -1, 4 + 8 * k, NULL), -1, 0, NULL));
                        s2[k] = f77_select(changed, st[k], hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, slot, -1, 8 + 8 * k, NULL), -1, 0, NULL));
                        l2[k] = f77_select(changed, lo[i][k], hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, slot, -1, 4 + 8 * r2 + 4 * k, NULL), -1, 0, NULL));
                    }
                    f77_ptr_desc_set(s, r, e2, s2, l2);
                } else f77_ptr_desc_set(s, r, ext[i], st, lo[i]);
            } else {
                if (f77_sty[s] == TY_DERIVED && f77_dt_nalloc(f77_sdt[s]) > 0) {
                    /* its elements' ALLOCATABLE components go with it */
                    int n;
                    n = hi_emit(HI_SNE, TY_INT, cur, f77_iconst(0), 0, NULL);
                    for (k = 0; k < f77_srank[s]; k++)
                        n = hi_emit(HI_MUL, TY_INT, n, hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, slot, -1, 4 + 8 * k, NULL), -1, 0, NULL), 0, NULL);
                    f77_dta_free_at(cur, f77_sdt[s], f77_unless_stat(statp, n));
                }
                args[0] = cur;
                args[1] = statp >= 0 ? statp : f77_iconst(0);
                r = f77_call_i("f77_deallocate", 2, args);
                hi_emit(HI_STORE, TY_INT, slot, r, 0, NULL);
            }
            continue;
        }
        cur = f77_desc_base(s);
        args[0] = cur;
        if (alloc) {
            int n;
            int changed;
            n = ext[i][0];
            for (k = 1; k < f77_srank[s]; k++) n = hi_emit(HI_MUL, TY_INT, n, ext[i][k], 0, NULL);
            args[1] = hi_emit(HI_MUL, TY_INT, n, f77_iconst(f77_esize(s)), 0, NULL);
            args[2] = statp >= 0 ? statp : f77_iconst(0);
            r = f77_call_i("f77_allocate", 3, args);
            changed = hi_emit(HI_SNE, TY_INT, r, cur, 0, NULL);
            f77_alloc_starts(s, r, hi_emit(HI_MUL, TY_INT, n, changed, 0, NULL));
            for (k = 0; k < f77_srank[s]; k++) {
                int ol;
                int oe;
                ol = f77_desc_load(s, 4 + 8 * k);
                oe = f77_desc_load(s, 8 + 8 * k);
                hi_emit(HI_STORE, TY_INT, f77_desc_at(s, 4 + 8 * k), f77_select(changed, lo[i][k], ol), 0, NULL);
                hi_emit(HI_STORE, TY_INT, f77_desc_at(s, 8 + 8 * k), f77_select(changed, ext[i][k], oe), 0, NULL);
            }
        } else {
            if (f77_sty[s] == TY_DERIVED) f77_dta_free_at(cur, f77_sdt[s], f77_unless_stat(statp, f77_alloc_count(s)));
            args[1] = statp >= 0 ? statp : f77_iconst(0);
            r = f77_call_i("f77_deallocate", 2, args);
        }
        hi_emit(HI_STORE, TY_INT, f77_desc_at(s, 0), r, 0, NULL);
    }
}

/* ALLOCATABLE components (the Fortran 95 TR's) and default
 * initialization (Fortran 95).  A structure of a type with either
 * (f77_dt_starts) starts as its type says, the ALLOCATABLE components
 * unallocated -- a local at the end of the declaration part, a FUNCTION's
 * result too, an INTENT(OUT) dummy; a static one in its image (f77_dfl_static;
 * zero is unallocated); one ALLOCATEd, then -- and a RETURN frees a local's
 * ALLOCATABLE components (an unSAVEd one's), an INTENT(OUT) dummy's on
 * entry, DEALLOCATE its object's.  f77_dta_free_at frees those of count
 * structures (a value) from addr. */
static void f77_dta_free_at(int addr, int dt, int count);
static void f77_dtf_after(int r) {
    int q; int b; int k;
    if (f77_dtf_n == 0 || h_cbase[r] < 0) return;
    for (q = 0; q < h_val[r]; q++) {
        b = h_carg[h_cbase[r] + q];
        if (b >= 0 && h_kind[b] == HI_ADDI && h_val[b] == 0) b = h_src1[b];
        for (k = 0; k < f77_dtf_n; k++)
            if (f77_dtf_v[k] == b) {
                int dt;
                dt = f77_dtf_dt[k];
                f77_dtf_v[k] = f77_dtf_v[f77_dtf_n - 1]; f77_dtf_dt[k] = f77_dtf_dt[f77_dtf_n - 1];
                f77_dtf_n = f77_dtf_n - 1;
                /* freed at the end of the statement: here it would come
                 * between a call and its result's second word */
                if (f77_dtp_n < 64) { f77_dtp_v[f77_dtp_n] = b; f77_dtp_dt[f77_dtp_n] = dt; f77_dtp_n = f77_dtp_n + 1; }
                break;
            }
    }
}
static void f77_dtf_flush(void) {
    int k; int n;
    n = f77_dtp_n;
    f77_dtp_n = 0;
    if (!f77_cur_blk_live) return;          /* after a GO TO or RETURN: left (a leak, not a fault) */
    for (k = 0; k < n; k++) f77_dta_free_at(f77_dtp_v[k], f77_dtp_dt[k], f77_iconst(1));
}
static void f77_dta_free_at(int addr, int dt, int count) {
    int offs[F77_MAX_DTA]; int rk[F77_MAX_DTA]; int esz[F77_MAX_DTA]; int n; int i;
    n = f77_dta_list(dt, 0, offs, rk, esz, F77_MAX_DTA);
    for (i = 0; i < n; i++) {
        int args[3];
        args[0] = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, offs[i], NULL);
        args[1] = count;
        args[2] = f77_iconst(f77_dt_size[dt]);
        f77_call_i("f77_dta_free", 3, args);
    }
}
/* Is s a structure (or array of them) of this unit's own storage --
 * not a dummy, a module's or COMMON's, nor an ALLOCATABLE array's or a
 * POINTER's, which ALLOCATE makes -- of a type that starts as something? */
static int f77_dta_local(int s) {
    return f77_sty[s] == TY_DERIVED && !f77_sarg[s] && !f77_scom[s] && !f77_sassoc[s] && !f77_sptr[s] && !f77_salloc[s] &&
           s != f77_result_sym && f77_sname[s][0] != '%' && !f77_shidden[s] && f77_dt_starts(f77_sdt[s]);
}
/* The end of the declaration part: the unit's own structures that are
 * each call's -- in its frame, or static only for its internal
 * procedures -- its result and its INTENT(OUT) dummies start. */
static void f77_dta_entry(void) {
    int s;
    for (s = f77_scope_base; s < f77_nsym; s++) {
        int dt;
        dt = f77_sdt[s];
        if (f77_sty[s] != TY_DERIVED || dt < 0 || f77_sptr[s] || f77_salloc[s]) continue;
        if (f77_dt_nalloc(dt) < 0) {
            char m[F77_MAX_NAME + 80];
            sprintf(m, "%s: a type with more ALLOCATABLE components than f77 follows (%d)", f77_sname[s], F77_MAX_DTA);
            f77_error(m);
            continue;
        }
        if (!f77_dt_starts(dt)) continue;
        if (s == f77_result_sym || (f77_dta_local(s) && (f77_sgidx[s] < 0 || f77_shost[s] == 1))) {
            f77_sstored[s] = 1;
            f77_dfl_fill(f77_sval[s], dt, f77_nelem_v(s));
        } else if (f77_sarg[s] && f77_sintout[s] && f77_cur_dummy(f77_sname[s])) {
            int n;
            if (f77_sassz[s] || f77_sashape[s]) {
                /* Fortran 95 5.1.2.4.4 has no such assumed-size dummy; an
                 * assumed-shape one's elements are where its strides say */
                f77_error("an INTENT(OUT) assumed-shape or assumed-size array of a type with default initialization or ALLOCATABLE components is not supported");
                continue;
            }
            n = f77_nelem_v(s);
            if (f77_sopt[s]) n = f77_select(hi_emit(HI_SNE, TY_INT, f77_sval[s], f77_iconst(0), 0, NULL), n, f77_iconst(0));
            f77_dta_free_at(f77_sval[s], dt, n);
            f77_dfl_fill(f77_sval[s], dt, n);
        }
    }
}

/* The elements ALLOCATABLE array s has, as a value: 0 unallocated. */
static int f77_alloc_count(int s) {
    int n; int k;
    n = hi_emit(HI_SNE, TY_INT, f77_desc_base(s), f77_iconst(0), 0, NULL);
    for (k = 0; k < f77_srank[s]; k++) n = hi_emit(HI_MUL, TY_INT, n, f77_desc_load(s, 8 + 8 * k), 0, NULL);
    return n;
}

/* A structure of type dt assigned (intrinsic assignment) at addr from
 * the value v: its bytes, then each ALLOCATABLE component given storage
 * of its own (a copy), the target's old storage freed after -- or, from
 * a FUNCTION's result just made (f77_dt_fresh), its storage taken over. */
static void f77_dt_assign(int addr, int v, int dt) {
    int offs[F77_MAX_DTA]; int rk[F77_MAX_DTA]; int esz[F77_MAX_DTA]; int old[F77_MAX_DTA]; int n; int i; int fresh;
    if (dt < 0) return;                 /* a type an earlier error left unknown */
    n = f77_dta_list(dt, 0, offs, rk, esz, F77_MAX_DTA);
    fresh = 0;
    for (i = 0; i < f77_dtf_n; i++)
        if (f77_dtf_v[i] == v) {                 /* taken over, not freed */
            fresh = 1;
            f77_dtf_v[i] = f77_dtf_v[f77_dtf_n - 1]; f77_dtf_dt[i] = f77_dtf_dt[f77_dtf_n - 1];
            f77_dtf_n = f77_dtf_n - 1;
            break;
        }
    if (n < 0) { f77_error("a type with more ALLOCATABLE components than f77 follows"); return; }
    for (i = 0; i < n; i++) old[i] = hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, offs[i], NULL), -1, 0, NULL);
    f77_copy_n(addr, f77_dcx_arg(v), f77_iconst(f77_dt_size[dt]));
    for (i = 0; i < n; i++) {
        int args[3];
        if (!fresh) {
            args[0] = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, offs[i], NULL);
            args[1] = f77_iconst(rk[i]); args[2] = f77_iconst(esz[i]);
            f77_call_i("f77_dta_dup", 3, args);
        }
    }
    for (i = 0; i < n; i++) {
        int args[1];
        args[0] = old[i];
        f77_call_i("f77_dealloc_auto", 1, args);
    }
}

/* A RETURN frees the subprogram's allocated, unSAVEd ALLOCATABLE arrays
 * (Fortran 95's rule).  Its units are never spliced (f77_unosplice). */
static void f77_alloc_free_all(void) {
    int s;
    for (s = f77_scope_base; s < f77_nsym; s++) {
        int args[1];
        if (f77_dta_local(s) && (!f77_ssaved[s] || f77_shost[s] == 1) && f77_ukind[f77_cur_unit] != F77_UNIT_PROGRAM)
            f77_dta_free_at(f77_sval[s], f77_sdt[s], f77_nelem_v(s));
        if (f77_sauto[s] && !f77_decls_open) {
            args[0] = f77_sval[s];
            f77_call_i("f77_dealloc_auto", 1, args);
            continue;
        }
        if (!f77_salloc[s] || f77_sarg[s]) continue;
        if (f77_ssaved[s] && f77_shost[s] != 1) continue;
        if (f77_sty[s] == TY_DERIVED) f77_dta_free_at(f77_desc_base(s), f77_sdt[s], f77_alloc_count(s));
        args[0] = f77_desc_base(s);
        f77_call_i("f77_dealloc_auto", 1, args);
        /* static for its internal procedures, but not SAVEd: unallocated
         * again for the next call */
        if (f77_shost[s] == 1) hi_emit(HI_STORE, TY_INT, f77_desc_at(s, 0), f77_iconst(0), 0, NULL);
    }
}

/* The ALLOCATABLE guard: an ALLOCATABLE's slot is its descriptor, and code
 * that took it for the array's storage -- an element address, an actual
 * argument, a whole-array I/O item -- would address the descriptor.  Every
 * use of the slot must be f77_desc_at's ADDI; any other stops the unit. */
static void f77_desc_guard(void) {
    int s;
    int i;
    for (s = f77_scope_base; s < f77_nsym; s++) {
        int d;
        if (!f77_salloc[s] && !f77_sashape[s] && !f77_sptr[s]) continue;     /* a scalar POINTER's slot too */
        if (f77_shidden[s]) continue;            /* its descriptor is built here */
        d = f77_sval[s];
        for (i = 0; i < h_ninst; i++) {
            int bad;
            if (h_kind[i] == HI_NOP) continue;
            bad = 0;
            if (h_kind[i] != HI_BR && h_kind[i] != HI_BRC && h_kind[i] != HI_JMPTAB && h_src2[i] == d) bad = 1;
            if (h_kind[i] != HI_BR && h_src1[i] == d && h_kind[i] != HI_ADDI) bad = 1;
            if ((h_kind[i] == HI_CALL || h_kind[i] == HI_CALLP) && h_cbase[i] >= 0 && f77_salloc[s]) {
                int q;
                for (q = 0; q < h_val[i]; q++) if (h_carg[h_cbase[i] + q] == d) bad = 1;
            }
            if (bad) {
                char m[F77_MAX_NAME + 80];
                if (getenv("F77_DCX_DEBUG")) fprintf(stderr, "desc guard: inst %d kind %d src1 %d src2 %d (line %d)\n", i, h_kind[i], h_src1[i], h_src2[i], lx_line);
                sprintf(m, "the %s array %s is not supported in this context yet",
                        f77_salloc[s] ? "ALLOCATABLE" : "assumed-shape", f77_sname[s]);
                f77_error(m);
                return;
            }
        }
    }
}

/* SELECT CASE (Fortran 90 8.1.3).  The selector, INTEGER, LOGICAL or
 * CHARACTER, is evaluated once; each CASE then tests it in turn against
 * its values -- v, lo:, :hi, lo:hi, constants of its type -- and runs its
 * block or goes on to the next CASE's test; CASE DEFAULT, wherever it
 * is, gets what no test took.  One pass: each CASE's test is emitted
 * where the CASE is, the chain of tests ending at END SELECT.  No value
 * may be in two CASEs (checked here, as gfortran checks it). */
#define F77_MAX_CS 1024
static int f77_cs_haslo[F77_MAX_CS]; static int f77_cs_hashi[F77_MAX_CS];
static int f77_cs_lo[F77_MAX_CS];    static int f77_cs_hi[F77_MAX_CS];    /* values; CHARACTER: string indexes */
static int f77_ncs;

static void f77_stmt_select(void) {
    int v; int b_test; int kind;
    f77_scan_from(10);
    f77_tok();                                   /* ( */
    v = f77_expr();
    if (ex_ty == TY_CHAR) kind = 2;
    else if (ex_ty == TY_INT) kind = ex_log ? 1 : 0;
    else {
        /* said, and the construct opened all the same: its CASEs and END
         * SELECT are not then refused as strays */
        f77_error("SELECT CASE needs an INTEGER, LOGICAL or CHARACTER expression");
        kind = 0;
        v = f77_iconst(0);
    }
    if (lx_t == T_RP) f77_tok();
    else { f77_error("expected ) after SELECT CASE's expression"); lx_t = T_EOF; }
    if (ctl_n >= F77_MAX_CTL) { f77_error("control nesting too deep"); return; }
    b_test = hir_new_block();
    ctl_kind[ctl_n] = F77_CTL_SELECT;
    ctl_var[ctl_n] = kind == 1 ? hi_emit(HI_SNE, TY_INT, v, f77_iconst(0), 0, NULL) : v;
    ctl_stephi[ctl_n] = kind == 2 ? ex_len : -1;
    ctl_skind[ctl_n] = kind;
    ctl_else[ctl_n] = b_test;
    ctl_exit[ctl_n] = hir_new_block();
    ctl_sdef[ctl_n] = -1;
    ctl_sbody[ctl_n] = 0;
    ctl_cs0[ctl_n] = f77_ncs;
    ctl_label[ctl_n] = -2;
    ctl_n = ctl_n + 1;
    f77_goto_blk(b_test);
}

/* Do two CHARACTER constants compare as a <= b, blank-padded (F90 7.2.3)?
 * Their order: <0, 0, >0. */
static int f77_cs_strcmp(int a, int b) {
    int la; int lb; int n; int i;
    la = lex_str_len[a]; lb = lex_str_len[b];
    n = la > lb ? la : lb;
    for (i = 0; i < n; i++) {
        int ca; int cb;
        ca = i < la ? (unsigned char)lex_strpool[lex_str_off[a] + i] : ' ';
        cb = i < lb ? (unsigned char)lex_strpool[lex_str_off[b] + i] : ' ';
        if (ca != cb) return ca - cb;
    }
    return 0;
}

/* One case value, a constant of the selector's kind: its value, or for
 * a CHARACTER one its string's index.  -1 (and said) when it is not. */
static int f77_cs_const(int kind, int *val) {
    int v;
    v = f77_expr();
    if (kind == 2) {
        if (ex_ty != TY_CHAR) { f77_error("a CASE value has the type of SELECT CASE's expression"); return -1; }
        if (h_kind[v] != HI_SADDR || ex_clen < 0) { f77_error("a CASE value is a constant"); return -1; }
        *val = h_val[v];
        return 0;
    }
    if (ex_ty != TY_INT || ex_log != (kind == 1)) { f77_error("a CASE value has the type of SELECT CASE's expression"); return -1; }
    if (!f77_hconst(v, val)) { f77_error("a CASE value is a constant"); return -1; }
    if (kind == 1) *val = *val != 0;
    return 0;
}

/* The order of two case values of a SELECT of this kind: <0, 0, >0. */
static int f77_cs_order(int kind, int x, int y) {
    if (kind == 2) return f77_cs_strcmp(x, y);
    return x < y ? -1 : x > y;
}

/* Do case values a and b (of one SELECT) share a value?  They do unless
 * one is empty (lo > hi) or ends below where the other starts. */
static int f77_cs_meet(int kind, int a, int b) {
    if (f77_cs_haslo[a] && f77_cs_hashi[a] && f77_cs_order(kind, f77_cs_lo[a], f77_cs_hi[a]) > 0) return 0;
    if (f77_cs_haslo[b] && f77_cs_hashi[b] && f77_cs_order(kind, f77_cs_lo[b], f77_cs_hi[b]) > 0) return 0;
    if (f77_cs_hashi[a] && f77_cs_haslo[b] && f77_cs_order(kind, f77_cs_hi[a], f77_cs_lo[b]) < 0) return 0;
    if (f77_cs_hashi[b] && f77_cs_haslo[a] && f77_cs_order(kind, f77_cs_hi[b], f77_cs_lo[a]) < 0) return 0;
    return 1;
}

static void f77_stmt_case(void) {
    int k; int kind; int dflt; int c; int nm_off;
    char *nm;
    k = ctl_n - 1;
    if (k < f77_ctl_base || ctl_kind[k] != F77_CTL_SELECT) { f77_error("CASE without SELECT CASE"); return; }
    kind = ctl_skind[k];
    dflt = f77_starts("CASEDEFAULT") != 0;
    nm_off = dflt ? 11 : f77_match_paren(4);
    nm = f77_name_tail(nm_off);
    if (!nm) { f77_error("unexpected text after CASE"); return; }
    f77_cname_match_opt(k, nm, "CASE");
    if (ctl_sbody[k]) f77_goto_blk(ctl_exit[k]);                /* the CASE before ends */
    ctl_sbody[k] = 1;
    if (dflt) {
        if (ctl_sdef[k] >= 0) { f77_error("a second CASE DEFAULT in one SELECT CASE"); return; }
        ctl_sdef[k] = hir_new_block();
        f77_begin_blk(ctl_sdef[k]);
        return;
    }
    f77_begin_blk(ctl_else[k]);
    f77_scan_from(5);
    c = -1;
    for (;;) {
        int haslo; int hashi; int lo; int hi; int t; int q;
        haslo = 0; hashi = 0; lo = 0; hi = 0;
        if (lx_t != T_COLON) {
            if (f77_cs_const(kind, &lo) < 0) { lx_t = T_EOF; return; }
            haslo = 1;
        }
        if (lx_t == T_COLON) {
            if (kind == 1) { f77_error("a LOGICAL CASE value is no range"); lx_t = T_EOF; return; }
            f77_tok();
            if (lx_t != T_COMMA && lx_t != T_RP) {
                if (f77_cs_const(kind, &hi) < 0) { lx_t = T_EOF; return; }
                hashi = 1;
            }
            if (!haslo && !hashi) { f77_error("a CASE range needs a bound"); lx_t = T_EOF; return; }
        } else { hi = lo; hashi = 1; }
        /* recorded, and checked against the SELECT's other values */
        if (f77_ncs >= F77_MAX_CS) { f77_error("too many CASE values"); lx_t = T_EOF; return; }
        f77_cs_haslo[f77_ncs] = haslo; f77_cs_hashi[f77_ncs] = hashi;
        f77_cs_lo[f77_ncs] = lo; f77_cs_hi[f77_ncs] = hi;
        for (q = ctl_cs0[k]; q < f77_ncs; q++)
            if (f77_cs_meet(kind, q, f77_ncs)) { f77_error("a value is in two CASEs of one SELECT CASE"); lx_t = T_EOF; return; }
        f77_ncs = f77_ncs + 1;
        /* the test */
        if (kind == 2) {
            int args[4]; int cmp; int tl; int th;
            tl = -1; th = -1;
            if (haslo) {
                args[0] = ctl_var[k]; args[1] = ctl_stephi[k];
                args[2] = hi_emit(HI_SADDR, HL_ADDR_TY, -1, -1, lo, NULL); args[3] = f77_iconst(lex_str_len[lo]);
                cmp = f77_call_i("f77_strcmp", 4, args);
                tl = hi_emit(haslo && hashi && lo == hi ? HI_SEQ : HI_SGE, TY_INT, cmp, f77_iconst(0), 0, NULL);
            }
            if (hashi && !(haslo && lo == hi)) {
                args[0] = ctl_var[k]; args[1] = ctl_stephi[k];
                args[2] = hi_emit(HI_SADDR, HL_ADDR_TY, -1, -1, hi, NULL); args[3] = f77_iconst(lex_str_len[hi]);
                cmp = f77_call_i("f77_strcmp", 4, args);
                th = hi_emit(HI_SLE, TY_INT, cmp, f77_iconst(0), 0, NULL);
            }
            t = tl < 0 ? th : th < 0 ? tl : hi_emit(HI_AND, TY_INT, tl, th, 0, NULL);
        } else if (haslo && hashi && lo == hi) {
            t = hi_emit(HI_SEQ, TY_INT, ctl_var[k], f77_iconst(lo), 0, NULL);
        } else {
            int tl; int th;
            tl = haslo ? hi_emit(HI_SGE, TY_INT, ctl_var[k], f77_iconst(lo), 0, NULL) : -1;
            th = hashi ? hi_emit(HI_SLE, TY_INT, ctl_var[k], f77_iconst(hi), 0, NULL) : -1;
            t = tl < 0 ? th : th < 0 ? tl : hi_emit(HI_AND, TY_INT, tl, th, 0, NULL);
        }
        c = c < 0 ? t : hi_emit(HI_OR, TY_INT, c, t, 0, NULL);
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
    if (lx_t != T_RP) { f77_error("expected ) after CASE values"); lx_t = T_EOF; return; }
    lx_t = T_EOF;                                /* [name]: checked above */
    {
        int b_body; int b_next;
        b_body = hir_new_block();
        b_next = hir_new_block();
        hi_emit(HI_BRC, TY_VOID, c, b_body, b_next, NULL);
        f77_cur_blk_live = 0;
        ctl_else[k] = b_next;
        f77_begin_blk(b_body);
    }
}

static void f77_stmt_endselect(void) {
    int k;
    k = ctl_n - 1;
    if (k < f77_ctl_base || ctl_kind[k] != F77_CTL_SELECT) { f77_error("END SELECT without SELECT CASE"); return; }
    f77_cname_match(k, f77_name_tail(9), "END SELECT");
    if (ctl_sbody[k]) f77_goto_blk(ctl_exit[k]);
    /* what no CASE took */
    f77_begin_blk(ctl_else[k]);
    f77_goto_blk(ctl_sdef[k] >= 0 ? ctl_sdef[k] : ctl_exit[k]);
    f77_begin_blk(ctl_exit[k]);
    f77_ncs = ctl_cs0[k];
    ctl_n = k;
}

/* EXIT and CYCLE (Fortran 90), of the innermost DO or of the DO the
 * construct name names: EXIT to the block after it, CYCLE to its step (a
 * counted DO; made here the first time, f77_close_top_do runs the step in
 * it) or its test (DO WHILE, DO forever).  EXIT from a named IF is
 * Fortran 2008's. */
static void f77_stmt_exit_cycle(int cycle) {
    int k;
    char *nm;
    static char m[120];
    nm = f77_name_tail(cycle ? 5 : 4);
    if (!nm) { f77_error(cycle ? "unexpected text after CYCLE" : "unexpected text after EXIT"); return; }
    k = ctl_n - 1;
    if (nm[0]) {
        while (k >= f77_ctl_base && strcmp(ctl_name[k], nm) != 0) k = k - 1;
        if (k < f77_ctl_base) {
            sprintf(m, "%s names %s, which is no construct around it", cycle ? "CYCLE" : "EXIT", nm);
            f77_error(m);
            return;
        }
        if (ctl_kind[k] != F77_CTL_DO) {
            sprintf(m, "%s names %s, %s construct, not a DO%s", cycle ? "CYCLE" : "EXIT", nm,
                    ctl_kind[k] == F77_CTL_SELECT ? "a SELECT CASE" : "an IF",
                    cycle ? "" : ctl_kind[k] == F77_CTL_SELECT ? " (EXIT from it is Fortran 2008)" : " (EXIT from an IF is Fortran 2008)");
            f77_error(m);
            return;
        }
    } else {
        while (k >= f77_ctl_base && ctl_kind[k] != F77_CTL_DO) k = k - 1;
        if (k < f77_ctl_base) { f77_error(cycle ? "CYCLE outside a DO loop" : "EXIT outside a DO loop"); return; }
    }
    if (!cycle) { f77_goto_blk(ctl_exit[k]); return; }
    if (ctl_var[k] < 0) { f77_goto_blk(ctl_test[k]); return; }
    if (ctl_cont[k] < 0) ctl_cont[k] = hir_new_block();
    f77_goto_blk(ctl_cont[k]);
}

/* Is the statement DO [label [,]] WHILE (e)? */
static int f77_is_dowhile(void) {
    int i;
    if (!f77_starts("DO")) return 0;
    i = 2;
    while (i < lx_stmt_len && lx_isdigit(lx_stmt[i])) i = i + 1;
    if (i > 2 && i < lx_stmt_len && lx_stmt[i] == ',') i = i + 1;
    if (i + 6 > lx_stmt_len || strncmp(lx_stmt + i, "WHILE(", 6) != 0) return 0;
    return f77_match_paren(i + 5) == lx_stmt_len;
}

/* Is the statement DO [label], with no loop control (Fortran 90): a loop
 * left only by EXIT, GO TO, RETURN or STOP? */
static int f77_is_doforever(void) {
    int i;
    if (!f77_starts("DO")) return 0;
    i = 2;
    while (i < lx_stmt_len && lx_isdigit(lx_stmt[i])) i = i + 1;
    return i == lx_stmt_len;
}

/* The text from off to the statement's end, when it is empty or one name
 * (a construct name after END DO, END IF, ELSE, EXIT, CYCLE); else 0. */
static char *f77_name_tail(int off) {
    int i;
    if (off >= lx_stmt_len) return lx_stmt + lx_stmt_len;
    if (!lx_isalpha(lx_stmt[off])) return 0;
    for (i = off + 1; i < lx_stmt_len; i++)
        if (!lx_isalpha(lx_stmt[i]) && !lx_isdigit(lx_stmt[i]) && lx_stmt[i] != '_') return 0;
    return lx_stmt + off;
}

/* The name (nm, possibly "") that what closes or continues construct k
 * (what: "END DO", "END IF", "ELSE") carries against the construct's own:
 * the same name, or none on both. */
static void f77_cname_match(int k, char *nm, char *what) {
    static char m[200];
    if (strcmp(ctl_name[k], nm) == 0) return;
    if (!ctl_name[k][0]) sprintf(m, "%s names %s; the construct has no name", what, nm);
    else if (!nm[0]) sprintf(m, "%s needs the construct name %s", what, ctl_name[k]);
    else sprintf(m, "%s names %s; the construct is %s", what, nm, ctl_name[k]);
    f77_error(m);
}

/* The same, for a statement inside construct k that may leave its name
 * off -- ELSE, ELSE IF, CASE (F90 8.1.2.1, 8.1.3.1): only the END needs
 * it.  (ELSE and ELSE IF without it had been refused.) */
static void f77_cname_match_opt(int k, char *nm, char *what) {
    if (nm[0]) f77_cname_match(k, nm, what);
}

/* A construct name on the statement now starting a construct: one per
 * construct in the unit, and no variable's. */
static void f77_cname_define(char *nm) {
    static char m[120];
    int i;
    if (f77_inline_depth > 0) return;
    if (f77_is_cname(nm)) { sprintf(m, "the construct name %s is used twice", nm); f77_error(m); return; }
    for (i = f77_scope_base; i < f77_nsym; i++)
        if (strcmp(f77_sname[i], nm) == 0) { sprintf(m, "%s is a variable; it cannot name a construct", nm); f77_error(m); return; }
    if (f77_ncname >= F77_MAX_CNAME) { f77_error("too many construct names"); return; }
    strcpy(f77_cnames[f77_ncname], nm);
    f77_ncname = f77_ncname + 1;
}

/* --- subprograms ------------------------------------------------------ */

#define F77_MAX_INLINE_DEPTH 3
/* Default 12 = inlining ON.  For most of this compiler's life the
 * default was 0: inlining measured 2.3x WORSE on LINPACK at every
 * threshold, and the frame note below blamed the by-reference
 * convention.  The convention was never the whole story.  The loss
 * was three register-allocator defects stacked: linear-interval
 * liveness inventing cross-loop interference, coloring failures
 * landing on the hottest nodes because nothing chose spill victims,
 * and pair pins leaking across gc_build rounds once iteration
 * existed.  With per-block liveness + iterated spilling (hir_regalloc)
 * those are gone and threshold 12 measures LINPACK 563M -> 526M
 * (1.048x clang).  F77_INLINE_MAX=<n> still overrides; 0 disables. */
#define F77_INLINE_MAX_STMTS 12

static int f77_inline_depth;
static int f77_inline_unit[F77_MAX_INLINE_DEPTH];
static int f77_inline_ret_blk;       /* where RETURN branches to */
static int f77_inline_result;        /* FUNCTION result symbol, or -1 */
static int f77_ustmts[F77_MAX_UNIT]; /* statement count per unit */
static int f77_unosplice[F77_MAX_UNIT]; /* unit holds scope-stateful
    declarations (COMMON/IMPLICIT/DATA/...) that cannot be re-parsed in
    an executable context: never inline it.  A false positive (DATAX=5
    prefix-matches DATA) only costs a missed inline. */
static int f77_inline_count;         /* diagnostics */



static int f77_result_sym;    /* FUNCTION: the symbol named after the unit */

static int f77_ident_cont(int c) {
    return lx_isalpha(c) || (c >= '0' && c <= '9');
}

/* Length of the identifier at `off`, or 0. */
static int f77_name_at(int off) {
    int n;
    if (off >= lx_stmt_len || !lx_isalpha(lx_stmt[off])) return 0;
    n = 1;
    while (off + n < lx_stmt_len && f77_ident_cont(lx_stmt[off + n]))
        n = n + 1;
    return n;
}

/* True if a blank was squeezed out somewhere in [lo, hi).  Index 0 is
 * the start of the statement, not a squeezed blank. */
static int f77_has_brk(int lo, int hi) {
    int i;
    i = lo;
    if (i < 1) i = 1;
    while (i < hi && i < lx_stmt_len) {
        if (lx_brk[i]) return 1;
        i = i + 1;
    }
    return 0;
}

/* Match `kw` at `off` as a complete token: the letters match, and the
 * next character is not glued onto a longer identifier.  A squeezed
 * blank before that next character (lx_brk) counts as a delimiter, so
 * FUNCTION is complete in `INTEGER FUNCTION F` but not in
 * `INTEGER FUNCTIONAL`.  Returns the offset just past `kw`, or -1. */
static int f77_kw_at(int off, char *kw) {
    int i;
    int k;
    k = 0;
    i = off;
    while (kw[k] != 0) {
        if (i >= lx_stmt_len) return -1;
        if (lx_stmt[i] != kw[k]) return -1;
        k = k + 1;
        i = i + 1;
    }
    if (i < lx_stmt_len && f77_ident_cont(lx_stmt[i]) && lx_brk[i] == 0)
        return -1;
    return i;
}

/* If the statement starts with `kw` as a complete token, or glued
 * specifically to FUNCTION (the INTEGERFUNCTIONF spelling), return
 * strlen(kw); else 0. */
static int f77_type_before_function(char *kw) {
    int n;
    n = (int)strlen(kw);
    if (lx_stmt_len < n) return 0;
    if (strncmp(lx_stmt, kw, n) != 0) return 0;
    if (f77_kw_at(0, kw) >= 0) return n;
    if (lx_stmt_len >= n + 8 && strncmp(lx_stmt + n, "FUNCTION", 8) == 0)
        return n;
    return 0;
}

/* Offset just past `[type] FUNCTION` if this is a function header
 * (`name (` follows); else -1.  Sets *ty_out to the result type.
 *
 * Two spellings, one rule: FUNCTION must be a complete token after
 * the type-spec (gfortran tokenizes on remaining spaces, so
 * FUNCTIONAL stays one name), except the fully squeezed no-space
 * form INTEGERFUNCTIONF(X) which the blank-squeeze was chosen for.
 * A FUNCTION statement also requires the dummy-list parenthesis
 * (F77 8.5); INTEGER FUNCTION G without parens is not a header. */
static int f77_function_kw_end(int *ty_out) {
    int off;
    int fn;
    int n;
    int ty;

    ty = TY_INT;
    off = 0;
    f77_hdr_clen = 1;
    f77_hdr_log = 0;
    f77_hdr_len = 0;
    f77_hdr_kind_off = -1;
    n = f77_type_before_function("DOUBLEPRECISION");
    if (lx_stmt_len > 5 && strncmp(lx_stmt, "TYPE(", 5) == 0) {
        /* TYPE(name) FUNCTION (Fortran 90) */
        int e;
        e = f77_match_paren(4);                  /* past its ) */
        if (e - 6 <= 0 || e - 6 >= F77_MAX_NAME || e + 8 > lx_stmt_len || strncmp(lx_stmt + e, "FUNCTION", 8) != 0) return -1;
        memcpy(f77_hdr_tname, lx_stmt + 5, (size_t)(e - 6));
        f77_hdr_tname[e - 6] = 0;
        off = e;
        ty = TY_DERIVED;
    }
    else if (n > 0) { off = n; ty = TY_DOUBLE; }
    else if ((n = f77_type_before_function("DOUBLECOMPLEX")) > 0) { off = n; ty = TY_DCPLX; }
    else if ((n = f77_type_before_function("CHARACTER")) > 0) {
        off = n;
        ty = TY_CHAR;
        if (off < lx_stmt_len && lx_stmt[off] == '(') {
            /* CHARACTER(LEN=n) FUNCTION, CHARACTER(n), (LEN=*) (Fortran 90):
             * the caller's to evaluate, as *(n) below is */
            int end;
            end = f77_match_paren(off);
            if (end < 0) return -1;
            f77_hdr_clen = -2;
            f77_hdr_clen_off = off;
            off = end;
        }
        else if (off < lx_stmt_len && lx_stmt[off] == '*') {
            /* *n or *(*) by text; *(cexpr) through the scanner. */
            off = off + 1;
            if (off + 2 < lx_stmt_len && lx_stmt[off] == '(' && lx_stmt[off + 1] == '*' &&
                lx_stmt[off + 2] == ')') {
                f77_hdr_clen = -1;
                off = off + 3;
            } else if (off < lx_stmt_len && lx_isdigit(lx_stmt[off])) {
                f77_hdr_clen = 0;
                while (off < lx_stmt_len && lx_isdigit(lx_stmt[off])) {
                    f77_hdr_clen = f77_hdr_clen * 10 + (lx_stmt[off] - '0');
                    off = off + 1;
                }
            } else if (off < lx_stmt_len && lx_stmt[off] == '(') {
                /* Not evaluated here: this is also the test for "is it
                 * a header at all", run in phase 1 where a PARAMETER in
                 * the length is not yet known.  The caller evaluates
                 * once the statement is known to be a header. */
                int end;
                end = f77_match_paren(off);
                if (end < 0) return -1;
                f77_hdr_clen = -2;
                f77_hdr_clen_off = off;
                off = end;
            }
        }
    }
    else {
        n = f77_type_before_function("INTEGER");
        if (n > 0) { off = n; ty = TY_INT; }
        else {
            n = f77_type_before_function("LOGICAL");
            if (n > 0) { off = n; ty = TY_INT; f77_hdr_log = 1; }
            else if ((n = f77_type_before_function("COMPLEX")) > 0) { off = n; ty = TY_CPLX; }
            else {
                n = f77_type_before_function("REAL");
                if (n > 0) { off = n; ty = TY_FLOAT; }
            }
        }
    }

    /* A kind after the type: REAL(8) FUNCTION F(X), REAL(KIND=WP) (Fortran
     * 90).  The caller evaluates it (f77_hdr_kind_off): this is the test
     * for a header, run where the kind's names may not be known yet. */
    if (ty != TY_CHAR && ty != TY_DERIVED && off > 0 && off < lx_stmt_len && lx_stmt[off] == '(') {
        int end;
        end = f77_match_paren(off);
        if (end < 0) return -1;
        f77_hdr_kind_off = off;
        off = end;
    }
    /* A length after the type: REAL*8 FUNCTION F(X) */
    if (ty != TY_CHAR && off > 0 && off + 1 < lx_stmt_len && lx_stmt[off] == '*' && lx_isdigit(lx_stmt[off + 1])) {
        int ln;
        ln = 0;
        off = off + 1;
        while (off < lx_stmt_len && lx_isdigit(lx_stmt[off])) { ln = ln * 10 + (lx_stmt[off] - '0'); off = off + 1; }
        ty = f77_lenty(ty, ln, f77_hdr_log, 0);
        f77_hdr_len = ln;
    }
    fn = f77_kw_at(off, "FUNCTION");
    if (fn < 0) {
        /* No-space spelling: only when no blank was squeezed in the
         * prefix through the name, so INTEGER FUNCTIONAL(N) (a blank
         * after INTEGER, FUNCTIONAL one word) is not INTEGER
         * FUNCTION AL(N). */
        if (off + 8 > lx_stmt_len) return -1;
        if (strncmp(lx_stmt + off, "FUNCTION", 8) != 0) return -1;
        n = f77_name_at(off + 8);
        if (n == 0) return -1;
        fn = off + 8;
        if (f77_has_brk(0, fn + n)) return -1;
    } else {
        n = f77_name_at(fn);
        if (n == 0) return -1;
    }
    /* fort370: the length after the name, CHARACTER FUNCTION F*10(X)
     * (F77 8.5) and IBM's INTEGER FUNCTION F*2(I) */
    if (fn + n + 1 < lx_stmt_len && lx_stmt[fn + n] == '*' && lx_isdigit(lx_stmt[fn + n + 1]) &&
        (ty != TY_CHAR || f77_hdr_clen == 1)) {
        int k;
        int ln;
        k = fn + n + 1;
        ln = 0;
        while (k < lx_stmt_len && lx_isdigit(lx_stmt[k])) { ln = ln * 10 + (lx_stmt[k] - '0'); k = k + 1; }
        if (k >= lx_stmt_len || lx_stmt[k] != '(' || f77_match_paren(k) != lx_stmt_len) return -1;
        if (ty == TY_CHAR) f77_hdr_clen = ln;
        else if (f77_hdr_len == 0) { ty = f77_lenty(ty, ln, f77_hdr_log, 0); f77_hdr_len = ln; }
        *ty_out = ty;
        return fn;
    }
    /* F77 8.5: the dummy list in parens is required, and nothing
     * follows it.  FUNCTIONAL(1)=10 is an array assignment, not
     * FUNCTION AL with dummy 1. */
    if (fn + n >= lx_stmt_len || lx_stmt[fn + n] != '(') return -1;
    if (f77_match_paren(fn + n) != lx_stmt_len) return -1;
    *ty_out = ty;
    return fn;
}

/* After a FUNCTION header's name token: its length, F*2, if any. */
static void f77_hdr_skip_len(void) {
    if (lx_t != T_STAR) return;
    f77_tok();
    if (lx_t == T_ICON) f77_tok();
}

/* If this statement is a `[type] FUNCTION name(...)` header, return the
 * result type; otherwise -1.  Checked before the type-declaration
 * keywords, because `REAL FUNCTION F(X)` squeezes to REALFUNCTIONF(X)
 * and would otherwise parse as a REAL declaration. */
static int f77_unit_header_ty(void) {
    int ty;
    if (f77_function_kw_end(&ty) < 0) return -1;
    return ty;
}

/* Characters to skip to reach the function name on a header we have
 * already classified.  8 is the bare-FUNCTION fallback. */
static int f77_function_skip(void) {
    int ty;
    int n;
    n = f77_function_kw_end(&ty);
    if (n < 0) return 8;
    return n;
}

/* Emit the unit's return.  A FUNCTION returns the variable named after
 * it, which F77 code assigns to; a SUBROUTINE and the main PROGRAM
 * return an int (the exit status, for the PROGRAM). */
static int f77_ret_code = -1;    /* RETURN e: the alternate-return index */

/* An array-valued FUNCTION's return: its result copied to the heap, the
 * caller's descriptor filled in (its strides in elements). */
static void f77_afn_copyout(void) {
    int s; int r; int k; int n; int str; int base; int nb; int args[3];
    s = f77_result_sym;
    r = f77_srank[s];
    n = f77_iconst(1);
    str = f77_iconst(1);
    for (k = 0; k < r; k++) {
        int lo; int hi; int e;
        f77_dim_bounds(s, k, &lo, &hi);
        e = f77_extent(lo, hi, f77_iconst(1));
        hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, f77_result_desc, -1, 4 + 8 * k, NULL), e, 0, NULL);
        hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, f77_result_desc, -1, 8 + 8 * k, NULL), str, 0, NULL);
        str = hi_emit(HI_MUL, TY_INT, str, e, 0, NULL);
        n = hi_emit(HI_MUL, TY_INT, n, e, 0, NULL);
    }
    nb = hi_emit(HI_MUL, TY_INT, n, f77_iconst(f77_esize(s)), 0, NULL);
    args[0] = f77_iconst(0); args[1] = nb; args[2] = f77_iconst(0);
    base = f77_call_i("f77_allocate", 3, args);
    hi_emit(HI_STORE, TY_INT, f77_result_desc, base, 0, NULL);
    args[0] = base; args[1] = f77_sval[s]; args[2] = nb;
    f77_call_i("memcpy", 3, args);
}

static void f77_emit_return(void) {
    int v;
    if (!f77_cur_blk_live) return;
    f77_emit_copyout();
    if (f77_inline_depth > 0) {
        /* Inside a spliced body a RETURN is a branch to the
         * continuation, not a machine return.  The FUNCTION result is
         * already in its variable, which the caller reads. */
        f77_goto_blk(f77_inline_ret_blk);
        return;
    }
    /* the result is copied out before an automatic one's storage is freed */
    if (f77_result_desc >= 0 && f77_result_sym >= 0) f77_afn_copyout();
    f77_alloc_free_all();
    if (f77_result_desc >= 0 && f77_result_sym >= 0) {
        hi_emit(HI_RET, TY_INT, f77_iconst(0), -1, 0, NULL);
        f77_cur_blk_live = 0;
        return;
    }
    if (f77_ukind[f77_cur_unit] == F77_UNIT_FUNC && f77_result_sym >= 0 &&
        (f77_sty[f77_result_sym] == TY_DCPLX || f77_sty[f77_result_sym] == TY_DERIVED)) {
        /* the result is in the caller's temporary already (hidden arg 0) */
        hi_emit(HI_RET, TY_INT, f77_iconst(0), -1, 0, NULL);
        f77_cur_blk_live = 0;
        return;
    }
    if (f77_ukind[f77_cur_unit] == F77_UNIT_FUNC && f77_result_sym >= 0) {
        v = f77_load_sym(f77_result_sym);
        if (ex_ty == TY_DOUBLE || ex_ty == TY_CPLX) {
            /* Wide result: lo in src1, hi in src2, and ty stays 0 --
             * the convention the C compiler uses for llong/double
             * returns on SLOW-32. */
            hi_emit(HI_RET, 0, v, ex_hi, 0, NULL);
            f77_cur_blk_live = 0;
            return;
        }
        hi_emit(HI_RET, 0, v, -1, 0, NULL);
        f77_cur_blk_live = 0;
        return;
    }
    hi_emit(HI_RET, TY_INT, f77_ret_code >= 0 ? f77_ret_code : f77_iconst(0), -1, 0, NULL);
    f77_cur_blk_live = 0;
}

/* Is the actual starting at the current token just a variable or a
 * single array element -- i.e. does a NAME, optionally followed by a
 * balanced subscript list, run to the very end of this argument?
 *
 * This is a text-level lookahead over the assembled statement rather
 * than a parse-and-rewind, because rewinding would mean un-emitting the
 * HIR the subscript expressions had already produced. */
static int f77_actual_is_simple(void) {
    int i;
    int depth;
    i = (int)(lx_rts - lx_stmt);       /* start of the current token */
    if (i < 0 || i >= lx_stmt_len) return 0;
    if (!lx_isalpha(lx_stmt[i])) return 0;
    for (;;) {
        while (i < lx_stmt_len &&
               (lx_isalpha(lx_stmt[i]) || lx_isdigit(lx_stmt[i]) || lx_stmt[i] == '_')) i = i + 1;
        if (i < lx_stmt_len && lx_stmt[i] == '(') {
            i = f77_match_paren(i);
            /* a CHARACTER array's section or element, a substring after it */
            if (i < lx_stmt_len && lx_stmt[i] == '(') i = f77_match_paren(i);
        }
        /* a designator's next component (Fortran 90) */
        if (i + 1 < lx_stmt_len && lx_stmt[i] == '%' && lx_isalpha(lx_stmt[i + 1])) { i = i + 1; continue; }
        break;
    }
    if (i >= lx_stmt_len) return 0;
    return lx_stmt[i] == ',' || lx_stmt[i] == ')';
}

/* Address of an actual argument.  Fortran is call-by-reference, so a
 * variable or array element is passed as its address; anything else is
 * evaluated into a temporary whose address is passed instead. */
/* The runtime's by-reference version of a specific intrinsic, for
 * passing it as an actual argument (F77 15.9.3: a subset of Table 5). */
static char *f77_intrinsic_proc(char *nm) {
    static char *tab[] = {
        "IABS", "ABS", "DABS", "SQRT", "DSQRT", "EXP", "DEXP", "ALOG", "DLOG",
        "ALOG10", "DLOG10", "SIN", "DSIN", "COS", "DCOS", "TAN", "DTAN",
        "ASIN", "DASIN", "ACOS", "DACOS", "ATAN", "DATAN", "ATAN2", "DATAN2",
        "SINH", "DSINH", "COSH", "DCOSH", "TANH", "DTANH", "AINT", "DINT",
        "ANINT", "DNINT", "NINT", "IDNINT", "MOD", "AMOD", "DMOD", "SIGN",
        "ISIGN", "DSIGN", "DIM", "IDIM", "DDIM", "DPROD", "LEN", "INDEX",
        "AIMAG", "CABS", "CSQRT", "CEXP", "CLOG", "CSIN", "CCOS", "CONJG", 0 };
    static char buf[F77_MAX_NAME + 8];
    int i;
    for (i = 0; tab[i]; i++) {
        if (strcmp(tab[i], nm) == 0) {
            char *q;
            strcpy(buf, "f77i_");
            q = buf + 5;
            while (*nm) { *q++ = (char)(*nm >= 'A' && *nm <= 'Z' ? *nm - 'A' + 'a' : *nm); nm++; }
            *q = 0;
            return strdup(buf);
        }
    }
    return NULL;
}

/* Index of an existing symbol, or -1 (no creation). */
static int f77_sym_find(char *nm) {
    int i;
    for (i = f77_scope_base; i < f77_nsym; i++)
        if (strcmp(f77_sname[i], nm) == 0) return i;
    return -1;
}

/* The symbol a name in a constant expression means, or -1.  Inside a
 * derived type's definition that is the enclosing unit's: a type's
 * components are no scope an expression's names are looked up in (F90
 * 14.1.2.5), so REAL(DP) :: X and CHARACTER(K) :: C(K) there name the
 * unit's DP and K, a component called K or not. */
static int f77_csym_find(char *nm) {
    int i;
    if (!f77_td_in) return f77_sym_find(nm);
    for (i = f77_td_scope; i < f77_td_base; i++)
        if (strcmp(f77_sname[i], nm) == 0) return i;
    return -1;
}

/* A dummy argument or a FUNCTION's result named as a module's entity the
 * procedure has by host association hides it (F90 12.1.2.2.1).  An
 * undeclared dummy named as a module's variable or PARAMETER had been
 * the module's. */
static void f77_hide_assoc(char *nm) {
    int s;
    s = f77_sym_find(nm);
    if (s >= 0 && f77_sassoc[s]) f77_sname[s][0] = '%';
}

/* s said POINTER (F90 5.1.2.4): its shape deferred, (:), if an array --
 * its descriptor a pointer's, the symbol read through it. */
static int f77_ptr_note(int s) {
    if (f77_sparam[s]) { f77_error("a PARAMETER cannot be a POINTER"); return 0; }
    if (f77_starg[s]) { f77_error("a POINTER cannot be a TARGET too"); return 0; }
    f77_sptr[s] = 1;
    if (f77_salloc[s]) { f77_salloc[s] = 0; f77_sashape[s] = 1; }
    else if (f77_srank[s] > 0) { f77_error("a POINTER array's shape is deferred, (:)"); return 0; }
    f77_realloc_sym(s);
    return 1;
}

/* s said OPTIONAL: a dummy argument's (F90 5.1.2.6). */
static void f77_opt_note(int s) {
    if (!f77_sarg[s] || s == f77_result_sym) { f77_error("OPTIONAL is a dummy argument's"); return; }
    f77_sopt[s] = 1;
}

/* The symbol a declaration of nm declares: a module's entity a module
 * procedure has by host association is hidden by it, a local of its own
 * (F90 12.1.2.2.1); one a USE gave cannot be declared again (11.3.2). */
static int f77_sym_decl(char *nm) {
    int s;
    s = f77_sym_find(nm);
    if (s >= 0 && f77_sassoc[s] == 2 && !(f77_sme[s] >= 0 && f77_me_iface[f77_sme[s]])) {
        char m[F77_MAX_NAME + 60];
        sprintf(m, "%s is a module's, by USE: it cannot be declared again", nm);
        f77_error(m);
        return s;
    }
    if (s >= 0 && f77_sassoc[s] == 1) f77_sname[s][0] = '%';      /* hidden: no Fortran name */
    if (s >= 0 && f77_sme[s] >= 0 && f77_me_iface[f77_sme[s]]) {
        char m[F77_MAX_NAME + 60];
        sprintf(m, "%s has an interface body: it is not declared again", nm);
        f77_error(m);
        return s;
    }
    return f77_sym(nm);
}

/* NAME(...) as an actual argument is a value, not a variable, unless NAME
 * is an array (an element) or a CHARACTER variable (a substring): it is a
 * function reference -- a statement function, an intrinsic, an EXTERNAL or
 * implicitly external function, or a dummy procedure.  This used to answer
 * yes for statement functions and intrinsics only, so F(G(1)) with G
 * external passed G's address as a variable and left (1) unparsed
 * ("expected ) after arguments"): LAPACK's DLAPY2(DNRM2(...), DNRM2(...))
 * in dgeev and its kin.  A FUNCTION of this file is filtered out before
 * this is asked (f77_find_func). */
static int f77_actual_is_call(char *nm) {
    int s;
    int after;
    after = (int)(lx_rte - lx_stmt);
    if (after >= lx_stmt_len || lx_stmt[after] != '(') return 0;   /* a bare name */
    if (f77_stf_find(nm) >= 0) return 1;
    s = f77_sym_find(nm);
    if (s < 0) return 1;                  /* undeclared and not an array */
    if (f77_srank[s] > 0) return 0;       /* an array element */
    if (f77_sty[s] == TY_CHAR) return f77_sexternal[s];   /* a substring, or a CHARACTER function */
    return 1;
}

/* Heap temporaries an actual argument made, freed after the call that
 * received them: f77_tfree_mark() before the actuals, f77_tfree_to(mark)
 * after the call.  TRANSFER's are freed; a section's (f77_section_actual)
 * is copied back to the section first, through the subscripts evaluated
 * before the call -- the call may change what they were made of. */
#define F77_MAX_TFREE 64
static int f77_tfree_list[F77_MAX_TFREE];
static int f77_tfree_sym[F77_MAX_TFREE];       /* a section's array, or -1 */
static int f77_tfree_unpack[F77_MAX_TFREE];    /* an assumed-shape array f77_as_pack ran for */
static int f77_tfree_idx[F77_MAX_TFREE][F77_MAX_RANK];
static int f77_tfree_trip[F77_MAX_TFREE][F77_MAX_RANK];
static int f77_tfree_lo[F77_MAX_TFREE][F77_MAX_RANK];
static int f77_tfree_st[F77_MAX_TFREE][F77_MAX_RANK];
static int f77_tfree_ext[F77_MAX_TFREE][F77_MAX_RANK];
static int f77_tfree_esz[F77_MAX_TFREE];       /* a section's: its elements' bytes in the temporary (HIR) */
static int f77_tfree_soff[F77_MAX_TFREE];      /* ... a CHARACTER one's substring offset in each, or -1 */
static int f77_ntfree;
static int f77_tfree_mark(void) { return f77_ntfree; }
static void f77_section_copy(int s, int tmp, int *idx, int *trip, int *lo, int *st, int *ext, int out, int esz, int soff);
static int f77_esize_v(int s);
static void f77_tfree_to(int mark) {
    int args[1];
    int e;
    while (f77_ntfree > mark) {
        f77_ntfree = f77_ntfree - 1;
        e = f77_ntfree;
        if (f77_tfree_unpack[e]) {
            int ua[4];
            int us;
            us = f77_tfree_sym[e];
            ua[0] = f77_sval[us];
            ua[1] = f77_iconst(f77_srank[us]);
            ua[2] = f77_esize_v(us);
            ua[3] = f77_tfree_list[e];
            f77_call_i("f77_as_unpack", 4, ua);
            continue;
        }
        if (f77_tfree_sym[e] >= 0)
            f77_section_copy(f77_tfree_sym[e], f77_tfree_list[e], f77_tfree_idx[e], f77_tfree_trip[e],
                             f77_tfree_lo[e], f77_tfree_st[e], f77_tfree_ext[e], 1,
                             f77_tfree_esz[e], f77_tfree_soff[e]);
        args[0] = f77_tfree_list[e];
        f77_call_i("f77_dealloc_auto", 1, args);
    }
}

/* An element's bytes, as an HIR value: a CHARACTER array's length is a
 * run-time one when it is assumed (*). */
static int f77_char_lenv(int s, int *clen);
static int f77_esize_v(int s) {
    int clen;
    if (f77_sty[s] == TY_CHAR && !f77_snar[s]) return f77_char_lenv(s, &clen);
    return f77_iconst(f77_esize(s));
}

/* n bytes (an HIR value) from src to dst. */
static void f77_copy_bytes(int dst, int src, int esz);
static void f77_copy_n(int dst, int src, int n) {
    int args[3];
    if (h_kind[n] == HI_ICONST) { f77_copy_bytes(dst, src, h_val[n]); return; }
    args[0] = dst; args[1] = src; args[2] = n;
    f77_call_i("memcpy", 3, args);
}

/* esz bytes from src to dst: words, or memcpy below a word. */
static void f77_copy_bytes(int dst, int src, int esz) {
    int o;
    if (esz % 4 != 0) {
        int args[3];
        args[0] = dst; args[1] = src; args[2] = f77_iconst(esz);
        f77_call_i("memcpy", 3, args);
        return;
    }
    for (o = 0; o < esz; o = o + 4) {
        int w;
        w = hi_emit(HI_LOAD, TY_INT, o ? hi_emit(HI_ADDI, HL_ADDR_TY, src, -1, o, NULL) : src, -1, 0, NULL);
        hi_emit(HI_STORE, TY_INT, o ? hi_emit(HI_ADDI, HL_ADDR_TY, dst, -1, o, NULL) : dst, w, 0, NULL);
    }
}

/* TRANSFER(SOURCE, MOLD [, SIZE]) as an actual argument (Fortran 90),
 * lx_t at the name: the bits of SOURCE as MOLD's type, a scalar when MOLD
 * is one and SIZE is absent, else an array of SIZE elements (or as many
 * as SOURCE fills).  The value is a heap temporary -- the callee's
 * changes to it reach nothing, as gfortran has it: LAPACK's xyyRFSX pass
 * TRANSFER(RWORK(1:2*N), (/ (ZERO,ZERO) /), N) beside RWORK itself -- and
 * the call frees it.  SOURCE is a scalar, a whole array or a section;
 * MOLD a scalar, an array or an array constructor, only its type read.
 * Bytes past SOURCE's are left undefined, as the standard leaves them. */
static int f77_tr_arr;     /* the last TRANSFER's result an array (MOLD one, or SIZE=) */
static int f77_tr_mty;     /* ... its MOLD's type, and size in bytes */
static int f77_tr_msz;
static int f77_tr_n;       /* ... the number of its elements (HIR), an array's */
static int f77_tr_mlog;    /* ... MOLD LOGICAL, and its f77_snar */
static int f77_tr_mnar;
static int f77_transfer_actual(void) {
    int srcb;          /* SOURCE's bytes */
    int resb;          /* the result's */
    int msz;
    int marr;
    int tmp;
    int args[3];
    int n;
    int mchar;         /* MOLD is CHARACTER: msz its length, the result's hidden one */
    mchar = 0;
    f77_tok();                                   /* TRANSFER */
    f77_tok();                                   /* ( */
    f77_tr_arr = 0; f77_tr_mty = -1; f77_tr_n = -1; f77_tr_mlog = 0; f77_tr_mnar = 0;
    /* SOURCE: copied below, once the temporary exists; parsed first, so
     * its value or its section's bounds are evaluated here. */
    {
        int s;
        int idx[F77_MAX_RANK]; int trip[F77_MAX_RANK];
        int lo[F77_MAX_RANK]; int hi[F77_MAX_RANK]; int st[F77_MAX_RANK];
        int ext[F77_MAX_RANK];
        int rank;
        int nt;
        int esz;
        int k;
        int sval;        /* a scalar SOURCE's address, or -1 */
        int after;
        int srcend;
        s = -1;
        sval = -1;
        rank = 0;
        esz = 0;
        nt = 0;
        after = (int)(lx_rte - lx_stmt);
        {
            /* where SOURCE ends: an array, an element or a section only
             * if its name and subscripts are the whole of it --
             * TRANSFER(R(1) * 2, ...) is an expression */
            int i; int d;
            d = 0;
            for (i = (int)(lx_rts - lx_stmt); i < lx_stmt_len; i++) {
                if (lx_stmt[i] == '\'' || lx_stmt[i] == '"') {
                    int q; q = lx_stmt[i];
                    for (i = i + 1; i < lx_stmt_len && lx_stmt[i] != q; i++) ;
                    continue;
                }
                if (lx_stmt[i] == '(') d++;
                else if (lx_stmt[i] == ')') { if (d == 0) break; d--; }
                else if (lx_stmt[i] == ',' && d == 0) break;
            }
            srcend = i;
        }
        if (lx_t == T_NAME && (s = f77_sym_find(lex_name)) >= 0 && f77_srank[s] > 0 && !f77_sparam[s] &&
            f77_text_is_operand(s, (int)(lx_rts - lx_stmt), srcend) &&
            (after >= lx_stmt_len || lx_stmt[after] != '(' || f77_sty[s] != TY_CHAR)) {
            f77_tok();
            rank = f77_srank[s];
            if (f77_sty[s] == TY_CHAR && f77_slen[s] < 0) { f77_error("TRANSFER of an assumed-length CHARACTER array is not supported"); return f77_iconst(0); }
            for (k = 0; k < F77_MAX_RANK; k++) idx[k] = -1;
            if (lx_t == T_LP && f77_paren_has_colon()) {
                f77_tok();
                nt = f77_section_subs(s, idx, trip, lo, hi, st);
                if (nt < 0) return f77_iconst(0);
            } else if (lx_t == T_LP) {
                f77_tok();
                sval = f77_subscript_addr(s);     /* one element */
                esz = f77_esize(s);
                rank = 0;
            } else {
                for (k = 0; k < rank; k++) {
                    trip[k] = 1;
                    f77_dim_bounds(s, k, &lo[k], &hi[k]);
                    if (hi[k] < 0) { f77_error("TRANSFER of an assumed-size array"); return f77_iconst(0); }
                    st[k] = f77_iconst(1);
                }
                nt = rank;
            }
            if (sval < 0) {
                esz = f77_esize(s);
                srcb = f77_iconst(esz);
                for (k = 0; k < rank; k++) {
                    int e;
                    if (!trip[k]) { ext[k] = f77_iconst(1); continue; }
                    e = hi_emit(HI_SUB, TY_INT, hi[k], lo[k], 0, NULL);
                    e = hi_emit(HI_ADD, TY_INT, e, st[k], 0, NULL);
                    e = hi_emit(HI_DIV, TY_INT, e, st[k], 0, NULL);
                    ext[k] = f77_select(hi_emit(HI_SGT, TY_INT, e, f77_iconst(0), 0, NULL), e, f77_iconst(0));
                    srcb = hi_emit(HI_MUL, TY_INT, srcb, ext[k], 0, NULL);
                }
            } else {
                srcb = f77_iconst(esz);
            }
        } else {
            int v; int vty; int vhi;
            v = f77_expr();
            vty = ex_ty; vhi = ex_hi;
            esz = f77_tysize(vty);
            if (vty == TY_CHAR) { sval = v; srcb = ex_len; esz = -1; }    /* its bytes, a run-time count perhaps */
            else if (vty == TY_DCPLX) sval = f77_dcx_arg(v);
            else {
                f77_frame = f77_frame + esz;
                sval = hi_emit(HI_ALLOCA, f77_aty(vty), -1, -1, 0 - f77_frame, NULL);
                f77_alloca_add(sval, 0 - f77_frame);
                f77_store_at(sval, vty, v, vty, vhi);
            }
            if (vty != TY_CHAR) srcb = f77_iconst(esz);
            s = -1;
        }
        if (lx_t != T_COMMA) { f77_error("TRANSFER needs a MOLD"); return f77_iconst(0); }
        f77_tok();
        /* MOLD: its type, and whether it is an array */
        marr = 0;
        after = (int)(lx_rte - lx_stmt);
        if (lx_t == T_LP && lx_rp < lx_rpe && *lx_rp == '/') {
            int ty0;
            f77_tok();                           /* ( */
            f77_tok();                           /* / */
            ty0 = -1;
            for (;;) {
                f77_expr();
                if (ty0 < 0) ty0 = ex_ty;
                else if (ex_ty != ty0) { f77_error("the values of an array constructor differ in type"); return f77_iconst(0); }
                if (lx_t != T_COMMA) break;
                f77_tok();
            }
            if (lx_t != T_SLASH) { f77_error("expected /) after an array constructor"); return f77_iconst(0); }
            f77_tok();
            if (lx_t != T_RP) { f77_error("expected /) after an array constructor"); return f77_iconst(0); }
            f77_tok();
            if (ty0 == TY_CHAR) {
                if (ex_clen < 0) { f77_error("TRANSFER's CHARACTER MOLD needs a length known here"); return f77_iconst(0); }
                msz = ex_clen;
                mchar = 1;
            } else msz = f77_tysize(ty0);
            f77_tr_mty = ty0;
            f77_tr_mlog = ex_log;
            marr = 1;
        } else {
            int ms;
            ms = lx_t == T_NAME ? f77_sym_find(lex_name) : -1;
            if (ms >= 0 && f77_srank[ms] > 0 && (after >= lx_stmt_len || lx_stmt[after] != '(')) {
                f77_tok();
                if (f77_sty[ms] == TY_CHAR && f77_slen[ms] < 0) { f77_error("TRANSFER's CHARACTER MOLD needs a length known here"); return f77_iconst(0); }
                if (f77_sty[ms] == TY_DERIVED) { f77_error("TRANSFER to a structure is not supported"); return f77_iconst(0); }
                mchar = f77_sty[ms] == TY_CHAR;
                msz = f77_esize(ms);
                f77_tr_mty = f77_sty[ms];
                f77_tr_mlog = f77_slog[ms];
                f77_tr_mnar = f77_snar[ms];
                marr = 1;
            } else {
                f77_expr();
                f77_tr_mty = ex_ty;
                f77_tr_mlog = ex_log;
                if (ex_ty == TY_DERIVED) { f77_error("TRANSFER to a structure is not supported"); return f77_iconst(0); }
                if (ex_ty == TY_CHAR) {
                    if (ex_clen < 0) { f77_error("TRANSFER's CHARACTER MOLD needs a length known here"); return f77_iconst(0); }
                    msz = ex_clen;
                    mchar = 1;
                } else msz = f77_tysize(ex_ty);
            }
        }
        if (lx_t == T_COMMA) {
            int v;
            f77_tok();
            if (lx_t == T_NAME && strcmp(lex_name, "SIZE") == 0 && lx_rp < lx_rpe && *lx_rp == '=') { f77_tok(); f77_tok(); }
            v = f77_expr();
            v = f77_cvt(v, &ex_hi, ex_ty, TY_INT);
            f77_tr_n = v;
            resb = hi_emit(HI_MUL, TY_INT, v, f77_iconst(msz), 0, NULL);
            f77_tr_arr = 1;
        } else if (marr) {
            /* as many elements as SOURCE fills, the last one partly */
            f77_tr_arr = 1;
            resb = hi_emit(HI_ADDI, TY_INT, srcb, -1, msz - 1, NULL);
            resb = hi_emit(HI_DIV, TY_INT, resb, f77_iconst(msz), 0, NULL);
            f77_tr_n = resb;
            resb = hi_emit(HI_MUL, TY_INT, resb, f77_iconst(msz), 0, NULL);
        } else {
            resb = f77_iconst(msz);
        }
        if (lx_t != T_RP) { f77_error("expected ) after TRANSFER's arguments"); return f77_iconst(0); }
        f77_tok();
        /* the temporary holds the larger of the two, so the copy fits */
        n = f77_select(hi_emit(HI_SGT, TY_INT, srcb, resb, 0, NULL), srcb, resb);
        args[0] = f77_iconst(0); args[1] = n; args[2] = f77_iconst(0);
        tmp = f77_call_i("f77_allocate", 3, args);
        if (sval >= 0) {
            if (esz < 0) f77_copy_n(tmp, sval, srcb);           /* a CHARACTER SOURCE */
            else f77_copy_bytes(tmp, sval, esz);
        } else {
            /* SOURCE's elements in array element order, the first
             * subscript fastest */
            F77Loop lp[F77_MAX_RANK];
            int pos;
            int cur[F77_MAX_RANK];
            int p;
            pos = f77_int_temp();
            hi_emit(HI_STORE, TY_INT, pos, f77_iconst(0), 0, NULL);
            for (k = rank - 1; k >= 0; k--)
                if (trip[k]) f77_loop_begin(&lp[k], lo[k], hi[k], st[k]);
            for (k = 0; k < rank; k++)
                cur[k] = trip[k] ? f77_sec_loopv(lo[k], hi_emit(HI_LOAD, TY_INT, lp[k].idx, -1, 0, NULL)) : idx[k];
            p = hi_emit(HI_LOAD, TY_INT, pos, -1, 0, NULL);
            f77_copy_bytes(hi_emit(HI_ADD, HL_ADDR_TY, tmp, p, 0, NULL), f77_elem_addr(s, cur, rank), esz);
            hi_emit(HI_STORE, TY_INT, pos, hi_emit(HI_ADDI, TY_INT, p, -1, esz, NULL), 0, NULL);
            for (k = 0; k < rank; k++)
                if (trip[k]) f77_loop_end(&lp[k]);
        }
    }
    if (f77_ntfree >= F77_MAX_TFREE) { f77_error("too many TRANSFER arguments in one statement"); return tmp; }
    f77_tfree_list[f77_ntfree] = tmp;
    f77_tfree_sym[f77_ntfree] = -1;
    f77_tfree_unpack[f77_ntfree] = 0;
    f77_ntfree = f77_ntfree + 1;
    f77_act_len = mchar ? f77_iconst(msz) : -1;
    f77_tr_msz = msz;
    return tmp;
}

/* TRANSFER in an expression, its name at text offset nm_at: a scalar MOLD's
 * value -- SOURCE's bytes read as its type (F90 13.13.110) -- from the
 * actual-argument code's temporary, read and freed here. */
static int f77_transfer_expr(int nm_at) {
    /* a scalar MOLD: SOURCE's bytes read as its type (F90
     * 13.13.110) -- the actual-argument code's temporary,
     * read and freed here */
    int tmp; int v; int args[1]; int mty; int mk; int open; int end;
    mk = f77_tfree_mark();
    open = nm_at + 8;                    /* TRANSFER( */
    end = f77_match_paren(open) - 1;
    f77_hoist(open + 1, &end);           /* a constructor or array-valued SOURCE, evaluated first */
    f77_scan_from(nm_at);                /* back to the name: f77_transfer_actual takes it */
    tmp = f77_transfer_actual();
    if (f77_tr_arr) { f77_error("TRANSFER with an array result is supported only as an actual argument"); ex_ty = TY_INT; return f77_iconst(0); }
    mty = f77_tr_mty;
    if (f77_ntfree > 0 && f77_tfree_list[f77_ntfree - 1] == tmp) f77_ntfree = f77_ntfree - 1;
    if (mty == TY_CHAR) {
        v = f77_char_temp(f77_tr_msz);
        f77_copy_n(v, tmp, f77_iconst(f77_tr_msz));
        ex_len = f77_iconst(f77_tr_msz); ex_clen = f77_tr_msz;
        ex_hi = -1;
    } else if (mty == TY_DCPLX) {
        v = f77_dcx_temp();
        f77_copy_n(v, tmp, f77_iconst(16));
        v = f77_dcx_mark(v);
        ex_hi = -1;
    } else v = f77_load_at(tmp, mty);
    {
        int vhi;
        vhi = ex_hi;
        args[0] = tmp;
        f77_call_i("f77_dealloc_auto", 1, args);
        ex_hi = vhi;
        f77_tfree_to(mk);
        ex_hi = vhi;
    }
    ex_ty = mty; ex_log = 0;
    if (mty == TY_CHAR) { ex_len = f77_iconst(f77_tr_msz); ex_clen = f77_tr_msz; ex_hi = -1; }
    return v;
}


/* Copy between a section and a contiguous temporary of its elements in
 * array element order (out: temporary to section), through subscripts
 * evaluated once: per dimension a scalar idx, or a triplet from lo by st
 * over ext elements. */
static void f77_section_copy(int s, int tmp, int *idx, int *trip, int *lo, int *st, int *ext, int out, int esz, int soff) {
    F77Loop lp[F77_MAX_RANK];
    int k; int rank; int pos; int p; int ea; int ta;
    int cur[F77_MAX_RANK];
    rank = f77_srank[s];
    pos = f77_int_temp();
    hi_emit(HI_STORE, TY_INT, pos, f77_iconst(0), 0, NULL);
    for (k = rank - 1; k >= 0; k--)
        if (trip[k]) f77_loop_begin(&lp[k], f77_iconst(0), hi_emit(HI_ADDI, TY_INT, ext[k], -1, -1, NULL), f77_iconst(1));
    for (k = 0; k < rank; k++)
        cur[k] = trip[k] ? f77_sec_at(lo[k], st[k], hi_emit(HI_LOAD, TY_INT, lp[k].idx, -1, 0, NULL)) : idx[k];
    ea = f77_elem_addr(s, cur, rank);
    if (soff >= 0) ea = hi_emit(HI_ADD, HL_ADDR_TY, ea, soff, 0, NULL);
    p = hi_emit(HI_LOAD, TY_INT, pos, -1, 0, NULL);
    ta = hi_emit(HI_ADD, HL_ADDR_TY, tmp, hi_emit(HI_MUL, TY_INT, p, esz, 0, NULL), 0, NULL);
    if (out) f77_copy_n(ea, ta, esz);
    else f77_copy_n(ta, ea, esz);
    hi_emit(HI_STORE, TY_INT, pos, hi_emit(HI_ADDI, TY_INT, p, -1, 1, NULL), 0, NULL);
    for (k = 0; k < rank; k++)
        if (trip[k]) f77_loop_end(&lp[k]);
}

/* Array actuals (Fortran 90), deferred: f77_actual_addr records a whole
 * array or a section here (f77_act_aa), and what the callee receives is
 * decided once the call knows its callee (f77_actuals_final): a
 * descriptor for an assumed-shape dummy, else the array's storage.  A
 * section's subscripts are evaluated where it is parsed. */
#define F77_MAX_AA 64
static int f77_aa_sym[F77_MAX_AA];
static int f77_aa_sec[F77_MAX_AA];
static int f77_aa_idx[F77_MAX_AA][F77_MAX_RANK];
static int f77_aa_trip[F77_MAX_AA][F77_MAX_RANK];
static int f77_aa_lo[F77_MAX_AA][F77_MAX_RANK];
static int f77_aa_st[F77_MAX_AA][F77_MAX_RANK];
static int f77_aa_ext[F77_MAX_AA][F77_MAX_RANK];
static int f77_aa_contig[F77_MAX_AA];
static int f77_aa_esz[F77_MAX_AA];     /* an element's bytes (HIR): a substring's for C(:)(2:3) */
static int f77_aa_soff[F77_MAX_AA];    /* ... and its offset in each element, or -1 */
static int f77_nsec_rank;              /* the rank of the section f77_aa_section parsed last */
static int f77_aa_new(int s) {
    int e;
    if (f77_naa >= F77_MAX_AA) { f77_error("too many array arguments in one statement"); return -1; }
    e = f77_naa;
    f77_naa = e + 1;
    f77_aa_sym[e] = s;
    f77_aa_sec[e] = 0;
    f77_aa_contig[e] = 0;
    f77_aa_esz[e] = f77_esize_v(s);
    f77_aa_soff[e] = -1;
    return e;
}

/* A section actual, lx_t past its '(': recorded, and a placeholder
 * returned.  Plainly contiguous -- its triplets the leading dimensions,
 * all but the last a bare ':', the last of stride 1: A(I:N), M(:,J),
 * M(:,J:K) -- of an array whose storage is one run. */
static int f77_aa_section(int s) {
    int hi[F77_MAX_RANK];
    int k; int nt; int last; int e;
    e = f77_aa_new(s);
    if (e < 0) return f77_iconst(0);
    f77_aa_sec[e] = 1;
    nt = f77_section_subs(s, f77_aa_idx[e], f77_aa_trip[e], f77_aa_lo[e], hi, f77_aa_st[e]);
    if (nt < 0) { f77_act_aa = -1; return f77_iconst(0); }
    if (f77_sec_has_vec(f77_aa_lo[e], f77_aa_trip[e], f77_srank[s])) {
        f77_error("a section with a vector subscript is not supported here");
        f77_act_aa = -1;
        return f77_iconst(0);
    }
    f77_nsec_rank = nt;
    last = -1;
    for (k = 0; k < f77_srank[s]; k++) {
        f77_aa_ext[e][k] = 0;
        if (f77_aa_trip[e][k]) { f77_aa_ext[e][k] = f77_extent(f77_aa_lo[e][k], hi[k], f77_aa_st[e][k]); last = k; }
    }
    f77_aa_contig[e] = !f77_sashape[s];
    for (k = 0; k < last; k++)
        if (!f77_aa_trip[e][k] || !f77_sec_full[k]) f77_aa_contig[e] = 0;
    if (last >= 0 && !(h_kind[f77_aa_st[e][last]] == HI_ICONST && h_val[f77_aa_st[e][last]] == 1)) f77_aa_contig[e] = 0;
    if (f77_sty[s] == TY_CHAR && lx_t == T_LP) {
        /* C(2:5)(1:2): the substring of each element, copied in and out */
        int clen;
        f77_aa_soff[e] = f77_substr_off(f77_aa_esz[e], (f77_char_lenv(s, &clen), clen));
        if (f77_aa_soff[e] < 0) { f77_act_aa = -1; return f77_iconst(0); }
        f77_aa_esz[e] = ex_len;
        f77_aa_contig[e] = 0;
    }
    f77_act_aa = e;
    return f77_iconst(0);
}

/* What a section gives a dummy that is not assumed-shape: its first
 * element's address when contiguous, else a heap temporary copied in now
 * and back out after the call (f77_tfree_to) -- the array element
 * sequence F90 12.4.1.4 gives. */
static int f77_aa_storage(int e) {
    int s; int k; int n; int tmp; int t;
    int first[F77_MAX_RANK];
    int args[3];
    s = f77_aa_sym[e];
    for (k = 0; k < f77_srank[s]; k++) first[k] = f77_aa_trip[e][k] ? f77_aa_lo[e][k] : f77_aa_idx[e][k];
    if (f77_aa_contig[e]) return f77_elem_addr(s, first, f77_srank[s]);
    if (f77_ntfree >= F77_MAX_TFREE) { f77_error("too many array temporaries in one statement"); return f77_iconst(0); }
    n = f77_iconst(1);
    for (k = 0; k < f77_srank[s]; k++)
        if (f77_aa_trip[e][k]) n = hi_emit(HI_MUL, TY_INT, n, f77_aa_ext[e][k], 0, NULL);
    args[0] = f77_iconst(0);
    args[1] = hi_emit(HI_MUL, TY_INT, n, f77_aa_esz[e], 0, NULL);
    args[2] = f77_iconst(0);
    tmp = f77_call_i("f77_allocate", 3, args);
    f77_section_copy(s, tmp, f77_aa_idx[e], f77_aa_trip[e], f77_aa_lo[e], f77_aa_st[e], f77_aa_ext[e], 0,
                     f77_aa_esz[e], f77_aa_soff[e]);
    t = f77_ntfree;
    f77_tfree_list[t] = tmp;
    f77_tfree_sym[t] = s;
    f77_tfree_unpack[t] = 0;
    f77_tfree_esz[t] = f77_aa_esz[e];
    f77_tfree_soff[t] = f77_aa_soff[e];
    for (k = 0; k < f77_srank[s]; k++) {
        f77_tfree_idx[t][k] = f77_aa_idx[e][k];
        f77_tfree_trip[t][k] = f77_aa_trip[e][k];
        f77_tfree_lo[t][k] = f77_aa_lo[e][k];
        f77_tfree_st[t][k] = f77_aa_st[e][k];
        f77_tfree_ext[t][k] = f77_aa_ext[e][k];
    }
    f77_ntfree = t + 1;
    return tmp;
}

/* A descriptor of array actual e for an assumed-shape dummy of rank r,
 * in the frame: the base address, then per dimension the extent and the
 * stride in elements -- a whole array's strides the products of its
 * extents, a section's the triplet's stride times its dimension's. */
static int f77_aa_desc(int e, int r) {
    int s; int k; int j; int desc; int base; int str; int rank;
    int first[F77_MAX_RANK];
    static char m[120];
    s = f77_aa_sym[e];
    rank = 0;
    if (f77_aa_sec[e]) { for (k = 0; k < f77_srank[s]; k++) rank = rank + (f77_aa_trip[e][k] ? 1 : 0); }
    else rank = f77_srank[s];
    if (rank != r) {
        sprintf(m, "an actual of rank %d for an assumed-shape dummy of rank %d", rank, r);
        f77_error(m);
        return f77_iconst(0);
    }
    if (!f77_aa_sec[e] && f77_sashape[s]) return f77_sval[s];      /* its own descriptor */
    desc = f77_char_temp(4 + 8 * r);
    if (f77_aa_sec[e]) {
        for (k = 0; k < f77_srank[s]; k++) first[k] = f77_aa_trip[e][k] ? f77_aa_lo[e][k] : f77_aa_idx[e][k];
        base = f77_elem_addr(s, first, f77_srank[s]);
    } else base = f77_salloc[s] ? f77_desc_base(s) : f77_sval[s];
    hi_emit(HI_STORE, TY_INT, desc, base, 0, NULL);
    str = f77_iconst(1);
    j = 0;
    for (k = 0; k < f77_srank[s]; k++) {
        int lo; int hi; int ext; int dstr;
        if (f77_sashape[s]) dstr = f77_desc_load(s, 8 + 8 * k);
        else dstr = str;
        if (!f77_sashape[s] && k + 1 < f77_srank[s]) {
            f77_dim_bounds(s, k, &lo, &hi);
            str = hi_emit(HI_MUL, TY_INT, str, f77_extent(lo, hi, f77_iconst(1)), 0, NULL);
        }
        if (f77_aa_sec[e]) {
            if (!f77_aa_trip[e][k]) continue;
            ext = f77_aa_ext[e][k];
            dstr = hi_emit(HI_MUL, TY_INT, dstr, f77_aa_st[e][k], 0, NULL);
        } else {
            f77_dim_bounds(s, k, &lo, &hi);
            if (hi < 0) { f77_error("an assumed-size array cannot be the actual of an assumed-shape dummy"); return f77_iconst(0); }
            ext = f77_extent(lo, hi, f77_iconst(1));
        }
        hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, desc, -1, 4 + 8 * j, NULL), ext, 0, NULL);
        hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, desc, -1, 8 + 8 * j, NULL), dstr, 0, NULL);
        j = j + 1;
    }
    return desc;
}

/* An assumed-shape array passed whole to a dummy that is not: its
 * elements in one run (f77_as_pack), back after the call. */
static int f77_aa_pack(int s) {
    int args[3];
    int run;
    int t;
    if (f77_ntfree >= F77_MAX_TFREE) { f77_error("too many array temporaries in one statement"); return f77_iconst(0); }
    args[0] = f77_sval[s];
    args[1] = f77_iconst(f77_srank[s]);
    args[2] = f77_esize_v(s);
    run = f77_call_i("f77_as_pack", 3, args);
    t = f77_ntfree;
    f77_tfree_list[t] = run;
    f77_tfree_sym[t] = s;
    f77_tfree_unpack[t] = 1;
    f77_ntfree = t + 1;
    return run;
}

/* Is nm a dummy argument of the unit being compiled -- of this entry,
 * where the unit has ENTRYs?  (Another entry's INTENT(OUT) dummy was
 * given its default values on the way in, over whatever this entry's
 * argument in the same position held.) */
static int f77_cur_dummy(char *nm) {
    int q;
    for (q = 0; q < f77_nfamd; q++)
        if (f77_famd_unit[q] == f77_cur_unit && strcmp(f77_famd_name[q], nm) == 0) return 1;
    return 0;
}

/* The rank of dummy k of unit u when it is assumed-shape (the scan), else 0. */
static int f77_unit_dummy_as(int u, int k) {
    int q; int n;
    n = 0;
    for (q = 0; q < f77_nfamd; q++)
        if (f77_famd_unit[q] == u) { if (n == k) return f77_famd_as[q]; n = n + 1; }
    return 0;
}

/* Once a call knows its callee -- unit u of this file, or module
 * procedure e, or neither (-1, -1): an implicit interface -- each actual
 * becomes what its dummy takes.  An assumed-shape dummy needs an explicit
 * interface (F90 12.3.1.1), so a unit of this file that is no module or
 * internal procedure is refused one. */
static int f77_run_desc(int base, int r, int *ext, int step);

/* An intrinsic's argument keyword kw= at the scanner: passed over. */
static void f77_kw_skip(char *kw) {
    if (lx_t == T_NAME && strcmp(lex_name, kw) == 0 && lx_rp < lx_rpe && *lx_rp == '=' && !(lx_rp + 1 < lx_rpe && lx_rp[1] == '=')) {
        f77_tok();
        f77_tok();
    }
}

/* An actual's keyword (Fortran 90 12.4.1), NAME= before it: taken into kw,
 * the scanner past the =; "" when there is none. */
static void f77_kw_take(char *kw) {
    kw[0] = 0;
    if (lx_t == T_NAME && lx_rp < lx_rpe && *lx_rp == '=' && !(lx_rp + 1 < lx_rpe && lx_rp[1] == '=')) {
        strcpy(kw, lex_name);
        f77_tok();
        f77_tok();
    }
}

/* The dummies of the procedure a call reaches -- unit u of this file, or
 * module procedure e: their number, names, and which are OPTIONAL and
 * CHARACTER.  -1 when not known (an implicit interface). */
static int f77_callee_dummies(int u, int e, char names[][F77_MAX_NAME], int *opt, int *isch) {
    int n; int q;
    n = 0;
    if (u >= 0) {
        for (q = 0; q < f77_nfamd && n < F77_MAX_ACTUALS; q++) {
            if (f77_famd_unit[q] != u) continue;
            strcpy(names[n], f77_famd_name[q]);
            opt[n] = f77_famd_opt[q];
            isch[n] = f77_famd_char[q];
            n = n + 1;
        }
        return n;
    }
    if (e >= 0 && f77_me_kind[e] == F77_ME_PROC) {
        char *p;
        p = f77_me_dnames[e];
        for (n = 0; n < f77_me_nargs[e] && n < 16; n++) {
            int k;
            k = 0;
            while (p && *p == ' ') p++;
            while (p && *p && *p != ' ' && k < F77_MAX_NAME - 1) names[n][k++] = *p++;
            names[n][k] = 0;
            opt[n] = (f77_me_argty[e][n] & F77_ARG_OPT) != 0;
            isch[n] = f77_me_argty[e][n] >= 0 && (f77_me_argty[e][n] & 15) == TY_CHAR;
        }
        return n;
    }
    return -1;
}

/* Are all of generic g's specifics ELEMENTAL (elem), or all array-valued
 * FUNCTIONs?  What a reference is must be known from its text, before
 * its actuals pick the specific: an elemental one's arguments are
 * operands of the array expression around it, an array-valued one is
 * evaluated whole. */
static int f77_generic_all(int g, int elem) {
    char *p; int any;
    any = 0;
    p = f77_me_str[g];
    while (*p) {
        char nm[F77_MAX_NAME]; int e;
        e = f77_gen_item(&p, f77_me_home[g], nm);
        if (e < 0 || f77_me_kind[e] != F77_ME_PROC) return 0;
        if (!(elem ? f77_me_elem[e] : f77_me_rrank[e] > 0)) return 0;
        any = 1;
    }
    return any;
}

/* A generic's specific, by the actuals' types and ranks; keywords not
 * taken through a generic yet. */
static int f77_generic_pick_kw(int g, int *tys, char kws[][F77_MAX_NAME], int n) {
    int i; int anykw;
    char *p;
    int m;
    anykw = 0;
    for (i = 0; i < n; i++) if (kws[i][0]) anykw = 1;
    if (!anykw) return f77_generic_pick(g, tys, n);
    /* keywords: each specific's dummies by name (F90 14.1.2.3), the
     * actuals put in their places, the rest OPTIONAL */
    m = f77_me_home[g];
    p = f77_me_str[g];
    while (*p) {
        char nm[F77_MAX_NAME];
        static char names[F77_MAX_ACTUALS][F77_MAX_NAME];
        int opt[F77_MAX_ACTUALS]; int isch[F77_MAX_ACTUALS]; int got[16];
        int k; int e; int nd; int ok;
        e = f77_gen_item(&p, m, nm);
        if (e < 0 || f77_me_kind[e] != F77_ME_PROC) continue;
        nd = f77_callee_dummies(-1, e, names, opt, isch);
        if (nd < n || nd > 16) continue;
        for (k = 0; k < nd; k++) got[k] = 0;
        ok = 1;
        for (i = 0; i < n && ok; i++) {
            int j; int t;
            if (!kws[i][0]) j = i;
            else { for (j = 0; j < nd; j++) if (strcmp(names[j], kws[i]) == 0) break; }
            if (j >= nd || got[j]) { ok = 0; break; }
            got[j] = 1;
            t = f77_me_argty[e][j];
            if ((t & 255) != (tys[i] & 255) || ((t >> 12) & 15) != ((tys[i] >> 12) & 15)) ok = 0;
            if ((tys[i] & 15) == TY_DERIVED && f77_gp_dts && f77_gp_dts[i] != f77_me_argdt[e][j]) ok = 0;
        }
        for (k = 0; k < nd && ok; k++) if (!got[k] && !opt[k]) ok = 0;
        if (ok) return e;
    }
    {
        char msg[160];
        sprintf(msg, "no procedure of the generic %s takes these arguments", f77_me_name[g]);
        f77_error(msg);
    }
    return -1;
}

/* Keyword actuals and absent OPTIONAL dummies (Fortran 90 12.4.1): the
 * actuals of a call to unit u or module procedure e put in their dummies'
 * order -- positional ones first, then by keyword -- and each absent
 * OPTIONAL dummy given a null address (and a CHARACTER one a length of
 * 0 among the hidden ones), marked absent (aas -2).  0 on error, said. */
static int f77_actuals_order(int u, int e, char *nm, int *addrs, int *lens, int *tys, int *aas,
                             char kws[][F77_MAX_NAME], int *pn, int *pss) {
    static char names[F77_MAX_ACTUALS][F77_MAX_NAME];
    int opt[F77_MAX_ACTUALS]; int isch[F77_MAX_ACTUALS]; int slot[F77_MAX_ACTUALS];
    int na[F77_MAX_ACTUALS]; int nl[F77_MAX_ACTUALS]; int nt[F77_MAX_ACTUALS]; int nz[F77_MAX_ACTUALS]; int np[F77_MAX_ACTUALS];
    int n; int nd; int i; int j; int anykw; int anyopt;
    char m[F77_MAX_NAME * 2 + 80];
    if (*pn > F77_MAX_ACTUALS) {
        sprintf(m, "%s: more arguments than f77 takes in one reference (F77_MAX_ACTUALS)", nm);
        f77_error(m);
        return 0;
    }
    n = *pn;
    anykw = 0;
    for (i = 0; i < n; i++) if (kws[i][0]) anykw = 1;
    nd = f77_callee_dummies(u, e, names, opt, isch);
    if (nd < 0 || (u >= 0 && f77_uhost[u] < 0)) {
        if (anykw) {
            sprintf(m, "keyword arguments to %s need an explicit interface", nm);
            f77_error(m);
            return 0;
        }
        return 1;
    }
    anyopt = 0;
    for (j = 0; j < nd; j++) if (opt[j]) anyopt = 1;
    if (!anykw && (n == nd || !anyopt)) return 1;       /* in order, all there (or F77's own business) */
    if (n > nd) { sprintf(m, "%s takes %d arguments, not %d", nm, nd, n); f77_error(m); return 0; }
    for (j = 0; j < nd; j++) slot[j] = -1;
    for (i = 0; i < n; i++) {
        if (!kws[i][0]) {
            if (i > 0 && kws[i - 1][0]) { f77_error("a positional argument after a keyword argument"); return 0; }
            slot[i] = i;
            continue;
        }
        for (j = 0; j < nd; j++) if (strcmp(names[j], kws[i]) == 0) break;
        if (j == nd) { sprintf(m, "%s has no dummy argument %s", nm, kws[i]); f77_error(m); return 0; }
        if (slot[j] >= 0) { sprintf(m, "the dummy argument %s of %s has two actuals", kws[i], nm); f77_error(m); return 0; }
        slot[j] = i;
    }
    for (j = 0; j < nd; j++) {
        if (slot[j] >= 0) {
            na[j] = addrs[slot[j]]; nl[j] = lens[slot[j]]; nt[j] = tys[slot[j]]; nz[j] = aas[slot[j]]; np[j] = pss[slot[j]];
            continue;
        }
        if (!opt[j]) { sprintf(m, "no actual argument for %s, which is not OPTIONAL, of %s", names[j], nm); f77_error(m); return 0; }
        na[j] = f77_iconst(0);
        nl[j] = isch[j] ? f77_iconst(0) : -1;
        nt[j] = -1;
        nz[j] = -2;
        np[j] = -1;
    }
    for (j = 0; j < nd; j++) { addrs[j] = na[j]; lens[j] = nl[j]; tys[j] = nt[j]; aas[j] = nz[j]; pss[j] = np[j]; }
    *pn = nd;
    return 1;
}

/* Is dummy i of unit u (or module procedure e) a POINTER? */
static int f77_dummy_is_ptr(int u, int e, int i) {
    int q; int n;
    if (u >= 0) {
        n = 0;
        for (q = 0; q < f77_nfamd; q++)
            if (f77_famd_unit[q] == u) { if (n == i) return f77_famd_ptr[q]; n = n + 1; }
        return 0;
    }
    if (e >= 0 && f77_me_kind[e] == F77_ME_PROC && i < 16) return (f77_me_argty[e][i] & F77_ARG_PTR) != 0;
    return 0;
}
static void f77_actuals_final(int *addrs, int *aas, int nargs, int u, int e, int *pss) {
    int i; int r;
    static char m[F77_MAX_NAME + 100];
    for (i = 0; i < nargs && i < F77_MAX_ACTUALS; i++) {
        r = 0;
        if (aas[i] == -2) continue;                  /* an absent OPTIONAL one */
        if (f77_dummy_is_ptr(u, e, i)) {
            /* a POINTER dummy: the actual pointer's slot or descriptor */
            if (pss[i] < 0) { f77_error("a POINTER dummy argument needs a POINTER actual"); continue; }
            addrs[i] = pss[i];
            continue;
        }
        if (u >= 0) r = f77_unit_dummy_as(u, i);
        else if (e >= 0 && i < 16) r = (f77_me_argty[e][i] >> 8) & 15;
        if (r > 0 && u >= 0 && f77_uhost[u] < 0) {
            sprintf(m, "%s has an assumed-shape dummy argument: it needs an explicit interface", f77_uname[u]);
            f77_error(m);
            return;
        }
        if (r > 0 && aas[i] < 0) {
            f77_error("an assumed-shape dummy needs an array or a section as its actual");
            continue;
        }
        if (aas[i] < 0) continue;
        if (r > 0 && f77_aa_soff[aas[i]] >= 0) {
            /* substrings of a section: their copy, and a descriptor of it */
            int ext[F77_MAX_RANK]; int k; int j; int ea;
            ea = aas[i];
            j = 0;
            for (k = 0; k < f77_srank[f77_aa_sym[ea]]; k++) if (f77_aa_trip[ea][k]) ext[j++] = f77_aa_ext[ea][k];
            if (j != r) { sprintf(m, "an actual of rank %d for an assumed-shape dummy of rank %d", j, r); f77_error(m); continue; }
            addrs[i] = f77_run_desc(f77_aa_storage(ea), r, ext, 1);
        }
        else if (r > 0) {
            int sy;
            sy = f77_aa_sym[aas[i]];
            addrs[i] = f77_aa_desc(aas[i], r);
            /* an absent OPTIONAL dummy passed on is absent: a descriptor
             * made here for one of explicit shape would be present */
            if (!f77_aa_sec[aas[i]] && f77_sopt[sy] && f77_sarg[sy] && !f77_sashape[sy])
                addrs[i] = f77_select(hi_emit(HI_SNE, TY_INT, f77_sval[sy], f77_iconst(0), 0, NULL), addrs[i], f77_iconst(0));
        }
        else if (f77_aa_sec[aas[i]]) addrs[i] = f77_aa_storage(aas[i]);
        else if (f77_sashape[f77_aa_sym[aas[i]]]) addrs[i] = f77_aa_pack(f77_aa_sym[aas[i]]);
    }
}

/* --- array-valued intrinsics and constructors as operands (Fortran 90)
 *
 * A one-pass compiler parses an array expression once per element, inside
 * the loops over its shape.  An array-valued intrinsic (MATMUL, TRANSPOSE,
 * RESHAPE, SPREAD, SHAPE, LBOUND and UBOUND without DIM) or a constructor
 * (/ ... /) inside such an expression is evaluated before those loops
 * instead, whole, into a heap temporary, and its text is replaced by the
 * name of a hidden array (f77_hidden_array) that holds it: from then on
 * it is an array like any other.  f77_hoist does that for a text range,
 * innermost reference first; each consumer -- an array assignment's right
 * side, a reduction's arguments, SIZE's, a WHERE mask, a call's actuals --
 * runs it on its own text before parsing it, and frees the temporaries
 * after (they go on the f77_tfree list). */
#define AV_NONE      0
#define AV_TRANSPOSE 1
#define AV_MATMUL    2
#define AV_RESHAPE   3
#define AV_SPREAD    4
#define AV_SHAPE     5
#define AV_LBOUND    6
#define AV_UBOUND    7
#define AV_ACON      8   /* (/ ... /) */
#define AV_PACK      9
#define AV_UNPACK   10
#define AV_CSHIFT   11
#define AV_EOSHIFT  12
#define AV_REDDIM   13   /* a reduction with DIM of rank 2 or more; MAXLOC, MINLOC without DIM */
#define AV_UFUNC    14   /* a reference to an array-valued FUNCTION */
#define AV_TRANSFER 15   /* TRANSFER whose MOLD is an array or with SIZE */

static int f77_hid_count;

/* A temporary on the f77_tfree list, freed by the consumer. */
static void f77_tfree_push(int tmp) {
    if (f77_ntfree >= F77_MAX_TFREE) { f77_error("too many array temporaries in one statement"); return; }
    f77_tfree_list[f77_ntfree] = tmp;
    f77_tfree_sym[f77_ntfree] = -1;
    f77_tfree_unpack[f77_ntfree] = 0;
    f77_ntfree = f77_ntfree + 1;
}

/* A hidden array of type ty (log: LOGICAL; nar: f77_snar) and rank r,
 * its descriptor at desc, lower bounds 1.  Its name (f77_hid_name) is
 * one the statement text can carry and no program's variable has. */
static void f77_hid_name(char *nm) {
    do { sprintf(nm, "F77T_%d_", f77_hid_count); f77_hid_count = f77_hid_count + 1; } while (f77_sym_find(nm) >= 0);
}
static int f77_hidden_array(int ty, int log, int nar, int r, int desc) {
    char nm[F77_MAX_NAME];
    int s;
    int k;
    f77_hid_name(nm);
    s = f77_sym_temp(TY_INT);
    strcpy(f77_sname[s], nm);
    f77_sty[s] = ty;
    f77_slog[s] = log;
    f77_snar[s] = nar;
    f77_srank[s] = r;
    f77_sashape[s] = 1;
    f77_shidden[s] = 1;
    f77_shcount[s] = -1;
    f77_sstored[s] = 1;
    for (k = 0; k < F77_MAX_RANK; k++) f77_shext[s][k] = -1;
    for (k = 0; k < r; k++) { f77_slo[s][k] = 1; f77_sext[s][k] = 1; f77_slov[s][k] = -1; f77_sextv[s][k] = -1; }
    f77_sval[s] = desc;
    return s;
}

/* Note hidden array h's extents ext[] that are constants. */
static void f77_hid_note_ext(int h, int r, int *ext) {
    int k; int c;
    for (k = 0; k < r && k < F77_MAX_RANK; k++)
        if (f77_hconst(ext[k], &c)) f77_shext[h][k] = c;
}

/* An extent of a hidden array (dimension k). */
static int f77_hid_ext(int s, int k) {
    if (f77_shext[s][k] >= 0) return f77_iconst(f77_shext[s][k]);
    if (f77_shcount[s] >= 0 && f77_srank[s] == 1) return f77_iconst(f77_shcount[s]);
    return f77_desc_load(s, 4 + 8 * k);
}

/* A descriptor in the frame for a run of storage at base: extents ext[],
 * `step` elements between consecutive ones. */
static int f77_run_desc(int base, int r, int *ext, int step) {
    int desc; int k; int str;
    desc = f77_char_temp(4 + 8 * r);
    hi_emit(HI_STORE, TY_INT, desc, base, 0, NULL);
    str = f77_iconst(step);
    for (k = 0; k < r; k++) {
        hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, desc, -1, 4 + 8 * k, NULL), ext[k], 0, NULL);
        hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, desc, -1, 8 + 8 * k, NULL), str, 0, NULL);
        if (k + 1 < r) str = hi_emit(HI_MUL, TY_INT, str, ext[k], 0, NULL);
    }
    return desc;
}

/* A new heap array of extents ext[] and element size esz, freed with the
 * consumer's temporaries: its hidden array. */
static int f77_temp_array(int ty, int log, int nar, int esz, int r, int *ext) {
    int n; int k; int base; int args[3];
    n = f77_iconst(1);
    for (k = 0; k < r; k++) n = hi_emit(HI_MUL, TY_INT, n, ext[k], 0, NULL);
    args[0] = f77_iconst(0);
    args[1] = hi_emit(HI_MUL, TY_INT, n, f77_iconst(esz), 0, NULL);
    args[2] = f77_iconst(0);
    base = f77_call_i("f77_allocate", 3, args);
    f77_tfree_push(base);
    k = f77_hidden_array(ty, log, nar, r, f77_run_desc(base, r, ext, 1));
    f77_hid_note_ext(k, r, ext);
    return k;
}

/* A CHARACTER hidden array's length is that of the array it was made
 * from, a constant or a run-time value; an array of structures' type is
 * its source's. */
static void f77_char_like(int dst, int src) {
    if (f77_sty[src] == TY_DERIVED) f77_sdt[dst] = f77_sdt[src];
    if (f77_sty[src] != TY_CHAR) return;
    f77_slen[dst] = f77_slen[src];
    f77_slenv[dst] = f77_slenv[src];
    if (f77_slen[src] < 0 && f77_slenv[src] < 0) { f77_slen[dst] = 1; f77_error("CHARACTER length is not known here"); }
}

/* A new heap array of extents ext[] like array src -- its type, and a
 * CHARACTER one's length -- freed with the consumer's temporaries. */
static int f77_temp_like(int src, int r, int *ext) {
    int n; int k; int base; int args[3]; int h;
    n = f77_iconst(1);
    for (k = 0; k < r; k++) n = hi_emit(HI_MUL, TY_INT, n, ext[k], 0, NULL);
    args[0] = f77_iconst(0);
    args[1] = hi_emit(HI_MUL, TY_INT, n, f77_esize_v(src), 0, NULL);
    args[2] = f77_iconst(0);
    base = f77_call_i("f77_allocate", 3, args);
    f77_tfree_push(base);
    h = f77_hidden_array(f77_sty[src], f77_slog[src], f77_snar[src], r, f77_run_desc(base, r, ext, 1));
    f77_char_like(h, src);
    f77_hid_note_ext(h, r, ext);
    return h;
}

/* Are arrays a and b of one type (structures: of one derived type)? */
static int f77_arr_same_type(int a, int b) {
    return f77_sty[a] == f77_sty[b] && f77_slog[a] == f77_slog[b] && (f77_sty[a] != TY_DERIVED || f77_sdt[a] == f77_sdt[b]);
}
/* Is the scalar f77_expr just left of array a's type? */
static int f77_val_arr_type(int a) {
    return ex_ty == f77_sty[a] && ex_log == f77_slog[a] && (ex_ty != TY_DERIVED || ex_dt == f77_sdt[a]);
}

/* Store a value of array r's type to its element at dst: a CHARACTER
 * one (v an address, vlen its length) blank-padded or truncated, a
 * structure (v its address) by its bytes. */
static void f77_store_elem(int r, int dst, int v, int vty, int vhi, int vlen) {
    if (f77_sty[r] == TY_CHAR) { f77_char_assign(dst, f77_esize_v(r), v, vlen); return; }
    if (f77_sty[r] == TY_DERIVED) { f77_copy_n(dst, f77_dcx_arg(v), f77_iconst(f77_esize(r))); return; }
    f77_store_at(dst, f77_mty(r), v, vty, vhi);
}

/* Does a CHARACTER length clen (a constant, or -1) agree with array a's?
 * The type parameters agree (F90 13.13); checked where both are known. */
static int f77_len_agrees(int a, int clen) {
    if (f77_sty[a] != TY_CHAR) return 1;
    return clen < 0 || f77_slen[a] < 0 || clen == f77_slen[a];
}

/* Copy an element of array h at src to array r's element at dst, the
 * two of one type: a CHARACTER one blank-padded or truncated to r's
 * length (PAD's, FIELD's may be another). */
static void f77_copy_elem(int r, int dst, int h, int src) {
    if (f77_sty[r] == TY_CHAR) { f77_char_assign(dst, f77_esize_v(r), src, f77_esize_v(h)); return; }
    f77_copy_n(dst, src, f77_esize_v(h));
}

/* A CHARACTER heap array of extents ext[], each element len bytes (an
 * HIR value; clen its constant or -1), freed with the consumer's
 * temporaries. */
static int f77_temp_char(int len, int clen, int r, int *ext) {
    int n; int k; int base; int args[3]; int h;
    n = f77_iconst(1);
    for (k = 0; k < r; k++) n = hi_emit(HI_MUL, TY_INT, n, ext[k], 0, NULL);
    args[0] = f77_iconst(0);
    args[1] = hi_emit(HI_MUL, TY_INT, n, len, 0, NULL);
    args[2] = f77_iconst(0);
    base = f77_call_i("f77_allocate", 3, args);
    f77_tfree_push(base);
    h = f77_hidden_array(TY_CHAR, 0, 0, r, f77_run_desc(base, r, ext, 1));
    f77_slen[h] = clen;
    f77_slenv[h] = clen >= 0 ? -1 : len;
    f77_hid_note_ext(h, r, ext);
    return h;
}

/* The address of element p (from 0, in array element order) of hidden
 * array s. */
static int f77_hid_elem_p(int s, int p) {
    int idx[F77_MAX_RANK];
    int k; int rem; int e;
    rem = p;
    for (k = 0; k < f77_srank[s]; k++) {
        if (k + 1 == f77_srank[s]) { idx[k] = hi_emit(HI_ADDI, TY_INT, rem, -1, 1, NULL); break; }
        e = f77_hid_ext(s, k);
        idx[k] = hi_emit(HI_ADDI, TY_INT, hi_emit(HI_REM, TY_INT, rem, e, 0, NULL), -1, 1, NULL);
        rem = hi_emit(HI_DIV, TY_INT, rem, e, 0, NULL);
    }
    return f77_elem_addr(s, idx, f77_srank[s]);
}

static int f77_av_operand(int from, int to);
static int f77_av_int(int from, int to, char *what);

/* A hidden array's number of elements. */
static int f77_hid_size(int s) {
    int n; int k;
    n = f77_iconst(1);
    for (k = 0; k < f77_srank[s]; k++) n = hi_emit(HI_MUL, TY_INT, n, f77_hid_ext(s, k), 0, NULL);
    return n;
}

/* A mask argument, the text [from, to): a LOGICAL array (*arr its hidden
 * array) or a LOGICAL scalar (*val).  0 on error. */
static int f77_av_mask(int from, int to, int *arr, int *val) {
    int at;
    *arr = -1;
    *val = -1;
    if (f77_aex_first(from, to, &at) >= 0) {
        *arr = f77_av_operand(from, to);
        if (*arr < 0) return 0;
        if (!f77_slog[*arr]) { f77_error("a MASK is LOGICAL"); return 0; }
        return 1;
    }
    *val = f77_expr_at(from, to);
    if (ex_ty != TY_INT || !ex_log) { f77_error("a MASK is LOGICAL"); return 0; }
    return 1;
}

/* Whether the mask holds for element p (from 0) of an array of its shape. */
static int f77_av_mask_at(int arr, int val, int p) {
    if (arr < 0) return val;
    return hi_emit(HI_LOAD, TY_INT, f77_hid_elem_p(arr, p), -1, 0, NULL);
}

/* PACK(ARRAY, MASK [, VECTOR]) (F90 13.13.77): ARRAY's elements the mask
 * holds for, in array element order -- then VECTOR's from there on, when
 * it is given, the result VECTOR's size. */
static int f77_av_pack(F77Args *A) {
    int ia; int im; int iv; int k; int a; int marr; int mval; int v; int n; int cnt; int r; int j; int ext[1];
    F77Loop lp;
    ia = -1; im = -1; iv = -1;
    for (k = 0; k < A->n; k++) {
        if ((A->kw[k][0] == 0 && k == 0) || strcmp(A->kw[k], "ARRAY") == 0) ia = k;
        else if ((A->kw[k][0] == 0 && k == 1) || strcmp(A->kw[k], "MASK") == 0) im = k;
        else if ((A->kw[k][0] == 0 && k == 2) || strcmp(A->kw[k], "VECTOR") == 0) iv = k;
        else return -2;
    }
    if (ia < 0 || im < 0) return -2;
    a = f77_av_operand(A->from[ia], A->to[ia]);
    if (a < 0) return -1;
    if (!f77_av_mask(A->from[im], A->to[im], &marr, &mval)) return -1;
    v = -1;
    if (iv >= 0) {
        v = f77_av_operand(A->from[iv], A->to[iv]);
        if (v < 0) return -1;
        if (f77_srank[v] != 1 || !f77_arr_same_type(v, a)) {
            f77_error("PACK's VECTOR is an array of rank 1 of ARRAY's type");
            return -1;
        }
    }
    n = f77_hid_size(a);
    cnt = f77_int_temp();
    hi_emit(HI_STORE, TY_INT, cnt, f77_iconst(0), 0, NULL);
    if (v >= 0) ext[0] = f77_hid_ext(v, 0);
    else {
        /* the count first */
        f77_loop_begin(&lp, f77_iconst(0), hi_emit(HI_ADDI, TY_INT, n, -1, -1, NULL), f77_iconst(1));
        {
            int p; int c;
            p = hi_emit(HI_LOAD, TY_INT, lp.idx, -1, 0, NULL);
            c = hi_emit(HI_SNE, TY_INT, f77_av_mask_at(marr, mval, p), f77_iconst(0), 0, NULL);
            hi_emit(HI_STORE, TY_INT, cnt, hi_emit(HI_ADD, TY_INT, hi_emit(HI_LOAD, TY_INT, cnt, -1, 0, NULL), c, 0, NULL), 0, NULL);
        }
        f77_loop_end(&lp);
        ext[0] = hi_emit(HI_LOAD, TY_INT, cnt, -1, 0, NULL);
        hi_emit(HI_STORE, TY_INT, cnt, f77_iconst(0), 0, NULL);
    }
    r = f77_temp_like(a, 1, ext);
    f77_loop_begin(&lp, f77_iconst(0), hi_emit(HI_ADDI, TY_INT, n, -1, -1, NULL), f77_iconst(1));
    {
        int p; int b_t; int b_n;
        p = hi_emit(HI_LOAD, TY_INT, lp.idx, -1, 0, NULL);
        b_t = hir_new_block(); b_n = hir_new_block();
        hi_emit(HI_BRC, TY_VOID, f77_av_mask_at(marr, mval, p), b_t, b_n, NULL);
        f77_cur_blk_live = 0;
        f77_begin_blk(b_t);
        j = hi_emit(HI_LOAD, TY_INT, cnt, -1, 0, NULL);
        f77_copy_n(f77_hid_elem_p(r, j), f77_hid_elem_p(a, p), f77_esize_v(a));
        hi_emit(HI_STORE, TY_INT, cnt, hi_emit(HI_ADDI, TY_INT, j, -1, 1, NULL), 0, NULL);
        f77_goto_blk(b_n);
        f77_begin_blk(b_n);
    }
    f77_loop_end(&lp);
    if (v >= 0) {
        /* the rest from VECTOR */
        j = hi_emit(HI_LOAD, TY_INT, cnt, -1, 0, NULL);
        f77_loop_begin(&lp, j, hi_emit(HI_ADDI, TY_INT, ext[0], -1, -1, NULL), f77_iconst(1));
        {
            int q;
            q = hi_emit(HI_LOAD, TY_INT, lp.idx, -1, 0, NULL);
            f77_copy_n(f77_hid_elem_p(r, q), f77_hid_elem_p(v, q), f77_esize_v(a));
        }
        f77_loop_end(&lp);
    }
    return r;
}

/* UNPACK(VECTOR, MASK, FIELD) (F90 13.13.110): MASK's shape; where it
 * holds the next of VECTOR's elements, elsewhere FIELD's (a scalar, or an
 * array of MASK's shape). */
static int f77_av_unpack(F77Args *A) {
    int iv; int im; int ifl; int k; int v; int msk; int fld; int fv; int fvhi; int fvlen; int r; int n; int cnt; int at;
    int ext[F77_MAX_RANK];
    F77Loop lp;
    iv = -1; im = -1; ifl = -1;
    for (k = 0; k < A->n; k++) {
        if ((A->kw[k][0] == 0 && k == 0) || strcmp(A->kw[k], "VECTOR") == 0) iv = k;
        else if ((A->kw[k][0] == 0 && k == 1) || strcmp(A->kw[k], "MASK") == 0) im = k;
        else if ((A->kw[k][0] == 0 && k == 2) || strcmp(A->kw[k], "FIELD") == 0) ifl = k;
        else return -2;
    }
    if (iv < 0 || im < 0 || ifl < 0) return -2;
    v = f77_av_operand(A->from[iv], A->to[iv]);
    if (v < 0) return -1;
    if (f77_srank[v] != 1) { f77_error("UNPACK's VECTOR is an array of rank 1"); return -1; }
    msk = f77_av_operand(A->from[im], A->to[im]);
    if (msk < 0) return -1;
    if (!f77_slog[msk]) { f77_error("a MASK is LOGICAL"); return -1; }
    fld = -1; fv = -1; fvhi = -1;
    if (f77_aex_first(A->from[ifl], A->to[ifl], &at) >= 0) {
        fld = f77_av_operand(A->from[ifl], A->to[ifl]);
        if (fld < 0) return -1;
        if (!f77_arr_same_type(fld, v)) { f77_error("UNPACK's FIELD differs in type from its VECTOR"); return -1; }
        if (f77_sty[fld] == TY_CHAR && !f77_len_agrees(v, f77_slen[fld])) { f77_error("UNPACK's FIELD differs in length from its VECTOR"); return -1; }
    } else {
        fv = f77_expr_at(A->from[ifl], A->to[ifl]);
        fvhi = ex_hi;
        fvlen = ex_len;
        if (!f77_val_arr_type(v)) { f77_error("UNPACK's FIELD differs in type from its VECTOR"); return -1; }
        if (ex_ty == TY_CHAR && !f77_len_agrees(v, ex_clen)) { f77_error("UNPACK's FIELD differs in length from its VECTOR"); return -1; }
    }
    for (k = 0; k < f77_srank[msk]; k++) ext[k] = f77_hid_ext(msk, k);
    r = f77_temp_like(v, f77_srank[msk], ext);
    n = f77_hid_size(msk);
    cnt = f77_int_temp();
    hi_emit(HI_STORE, TY_INT, cnt, f77_iconst(0), 0, NULL);
    f77_loop_begin(&lp, f77_iconst(0), hi_emit(HI_ADDI, TY_INT, n, -1, -1, NULL), f77_iconst(1));
    {
        int p; int dst; int b_t; int b_f; int b_j; int j;
        p = hi_emit(HI_LOAD, TY_INT, lp.idx, -1, 0, NULL);
        dst = f77_hid_elem_p(r, p);
        b_t = hir_new_block(); b_f = hir_new_block(); b_j = hir_new_block();
        hi_emit(HI_BRC, TY_VOID, f77_av_mask_at(msk, -1, p), b_t, b_f, NULL);
        f77_cur_blk_live = 0;
        f77_begin_blk(b_t);
        j = hi_emit(HI_LOAD, TY_INT, cnt, -1, 0, NULL);
        f77_copy_n(dst, f77_hid_elem_p(v, j), f77_esize_v(v));
        hi_emit(HI_STORE, TY_INT, cnt, hi_emit(HI_ADDI, TY_INT, j, -1, 1, NULL), 0, NULL);
        f77_goto_blk(b_j);
        f77_begin_blk(b_f);
        if (fld >= 0) f77_copy_elem(r, dst, fld, f77_hid_elem_p(fld, p));
        else f77_store_elem(r, dst, fv, f77_sty[v], fvhi, fvlen);
        f77_goto_blk(b_j);
        f77_begin_blk(b_j);
    }
    f77_loop_end(&lp);
    return r;
}

/* CSHIFT(ARRAY, SHIFT [, DIM]) and EOSHIFT(ARRAY, SHIFT [, BOUNDARY]
 * [, DIM]) (F90 13.13.25, 13.13.32): element i along DIM is ARRAY's
 * i+SHIFT -- circularly for CSHIFT, else BOUNDARY (0, .FALSE.) past
 * either end.  SHIFT and BOUNDARY are scalars, DIM a constant. */
/* Is hidden array h of array a's shape without dimension d (from 1), as
 * an array SHIFT or BOUNDARY must be?  Extents compared where constant. */
static int f77_av_line_shape(int h, int a, int d, char *what) {
    static char m[120];
    int k; int j; int x; int y;
    if (f77_srank[a] == 1 || f77_srank[h] != f77_srank[a] - 1) {
        sprintf(m, "%s is a scalar, or an array of rank one less than the array's", what);
        f77_error(m);
        return 0;
    }
    j = 0;
    for (k = 0; k < f77_srank[a]; k++) {
        if (k == d - 1) continue;
        if (f77_hconst(f77_hid_ext(h, j), &x) && f77_hconst(f77_hid_ext(a, k), &y) && x != y) {
            sprintf(m, "%s's shape is not the array's without dimension DIM", what);
            f77_error(m);
            return 0;
        }
        j = j + 1;
    }
    return 1;
}

static int f77_av_shift(F77Args *A, int eo) {
    int ia; int is; int ib; int id; int k; int a; int sh; int d; int r; int rank; int n;
    int bv; int bvhi; int bvlen; int shf; int bnd;
    int ext[F77_MAX_RANK]; int cur[F77_MAX_RANK]; int src[F77_MAX_RANK]; int red[F77_MAX_RANK];
    F77Loop lp[F77_MAX_RANK];
    ia = -1; is = -1; ib = -1; id = -1;
    for (k = 0; k < A->n; k++) {
        if ((A->kw[k][0] == 0 && k == 0) || strcmp(A->kw[k], "ARRAY") == 0) ia = k;
        else if ((A->kw[k][0] == 0 && k == 1) || strcmp(A->kw[k], "SHIFT") == 0) is = k;
        else if (eo && ((A->kw[k][0] == 0 && k == 2) || strcmp(A->kw[k], "BOUNDARY") == 0)) ib = k;
        else if ((A->kw[k][0] == 0 && k == (eo ? 3 : 2)) || strcmp(A->kw[k], "DIM") == 0) id = k;
        else return -2;
    }
    if (ia < 0 || is < 0) return -2;
    a = f77_av_operand(A->from[ia], A->to[ia]);
    if (a < 0) return -1;
    rank = f77_srank[a];
    d = 1;
    if (id >= 0) {
        d = f77_av_int(A->from[id], A->to[id], "DIM");
        if (h_kind[d] != HI_ICONST) { f77_error("DIM of CSHIFT and EOSHIFT is supported only as a constant"); return -1; }
        d = h_val[d];
        if (d < 1 || d > rank) { f77_error("DIM of CSHIFT and EOSHIFT is outside the array's rank"); return -1; }
    }
    for (k = 0; k < rank; k++) ext[k] = f77_hid_ext(a, k);
    /* SHIFT and BOUNDARY may be arrays of rank n-1, of the array's shape
     * without dimension DIM: one per line along it (F90 13.13.24, 32) */
    shf = -1; sh = -1;
    {
        int at;
        if (f77_aex_first(A->from[is], A->to[is], &at) >= 0) {
            shf = f77_av_operand(A->from[is], A->to[is]);
            if (shf < 0) return -1;
            if (f77_sty[shf] != TY_INT || f77_slog[shf]) { f77_error("SHIFT needs an INTEGER"); return -1; }
            if (!f77_av_line_shape(shf, a, d, "SHIFT")) return -1;
        } else sh = f77_av_int(A->from[is], A->to[is], "SHIFT");
    }
    bv = -1; bvhi = -1; bvlen = f77_iconst(0); bnd = -1;
    if (eo) {
        int at;
        if (ib >= 0 && f77_aex_first(A->from[ib], A->to[ib], &at) >= 0) {
            bnd = f77_av_operand(A->from[ib], A->to[ib]);
            if (bnd < 0) return -1;
            if (!f77_arr_same_type(bnd, a)) { f77_error("EOSHIFT's BOUNDARY differs in type from its ARRAY"); return -1; }
            if (f77_sty[bnd] == TY_CHAR && !f77_len_agrees(a, f77_slen[bnd])) { f77_error("EOSHIFT's BOUNDARY differs in length from its ARRAY"); return -1; }
            if (!f77_av_line_shape(bnd, a, d, "BOUNDARY")) return -1;
        } else if (ib >= 0) {
            bv = f77_expr_at(A->from[ib], A->to[ib]);
            bvhi = ex_hi;
            bvlen = ex_len;
            if (!f77_val_arr_type(a)) { f77_error("EOSHIFT's BOUNDARY differs in type from its ARRAY"); return -1; }
            if (!f77_len_agrees(a, ex_clen)) { f77_error("EOSHIFT's BOUNDARY differs in length from its ARRAY"); return -1; }
        } else if (f77_sty[a] == TY_DERIVED) {
            f77_error("EOSHIFT of structures needs a BOUNDARY");     /* F90 13.13.32 */
            return -1;
        } else if (f77_sty[a] == TY_CHAR) {
            bv = f77_iconst(0);                  /* blanks: no characters, padded */
        } else {
            bvhi = -1;
            bv = f77_cvt(f77_iconst(0), &bvhi, TY_INT, f77_sty[a]);
        }
    }
    r = f77_temp_like(a, rank, ext);
    n = ext[d - 1];
    for (k = rank - 1; k >= 0; k--) f77_loop_begin(&lp[k], f77_iconst(1), ext[k], f77_iconst(1));
    for (k = 0; k < rank; k++) { cur[k] = hi_emit(HI_LOAD, TY_INT, lp[k].idx, -1, 0, NULL); src[k] = cur[k]; }
    for (k = 0; k < rank; k++) if (k != d - 1) red[k < d - 1 ? k : k - 1] = cur[k];    /* the line's */
    if (shf >= 0) sh = hi_emit(HI_LOAD, TY_INT, f77_elem_addr(shf, red, rank - 1), -1, 0, NULL);
    {
        int j;
        j = hi_emit(HI_ADD, TY_INT, cur[d - 1], sh, 0, NULL);          /* i + SHIFT */
        if (!eo) {
            /* MOD(i - 1 + SHIFT, n) in 0..n-1, then + 1 */
            int q;
            q = hi_emit(HI_REM, TY_INT, hi_emit(HI_ADDI, TY_INT, j, -1, -1, NULL), n, 0, NULL);
            q = hi_emit(HI_ADD, TY_INT, q, f77_select(hi_emit(HI_SLT, TY_INT, q, f77_iconst(0), 0, NULL), n, f77_iconst(0)), 0, NULL);
            src[d - 1] = hi_emit(HI_ADDI, TY_INT, q, -1, 1, NULL);
            f77_copy_n(f77_elem_addr(r, cur, rank), f77_elem_addr(a, src, rank), f77_esize_v(a));
        } else {
            int in; int b_in; int b_out; int b_j; int dst;
            in = hi_emit(HI_AND, TY_INT, hi_emit(HI_SGT, TY_INT, j, f77_iconst(0), 0, NULL),
                         hi_emit(HI_SLE, TY_INT, j, n, 0, NULL), 0, NULL);
            dst = f77_elem_addr(r, cur, rank);
            b_in = hir_new_block(); b_out = hir_new_block(); b_j = hir_new_block();
            hi_emit(HI_BRC, TY_VOID, in, b_in, b_out, NULL);
            f77_cur_blk_live = 0;
            f77_begin_blk(b_in);
            src[d - 1] = j;
            f77_copy_n(dst, f77_elem_addr(a, src, rank), f77_esize_v(a));
            f77_goto_blk(b_j);
            f77_begin_blk(b_out);
            if (bnd >= 0) f77_copy_elem(r, dst, bnd, f77_elem_addr(bnd, red, rank - 1));
            else f77_store_elem(r, dst, bv, f77_sty[a], bvhi, bvlen);
            f77_goto_blk(b_j);
            f77_begin_blk(b_j);
        }
    }
    for (k = 0; k < rank; k++) f77_loop_end(&lp[k]);
    return r;
}

/* The reductions' names and codes, for those that give arrays. */
static int f77_red_in(char *nm) {
    if (strcmp(nm, "SUM") == 0) return IN_SUM;
    if (strcmp(nm, "PRODUCT") == 0) return IN_PRODUCT;
    if (strcmp(nm, "MAXVAL") == 0) return IN_MAXVAL;
    if (strcmp(nm, "MINVAL") == 0) return IN_MINVAL;
    if (strcmp(nm, "MAXLOC") == 0) return IN_MAXLOC;
    if (strcmp(nm, "MINLOC") == 0) return IN_MINLOC;
    if (strcmp(nm, "COUNT") == 0) return IN_COUNT;
    if (strcmp(nm, "ANY") == 0) return IN_ANY;
    if (strcmp(nm, "ALL") == 0) return IN_ALL;
    return IN_NONE;
}

/* A reduction's ARRAY (MASK for COUNT ANY ALL), DIM and MASK arguments,
 * as f77_reduce takes them; -1 when not given.  0 when the arguments are
 * not ones it takes. */
static int f77_red_roles(int in, F77Args *A, int *arr, int *dim, int *mask) {
    int k; int islog; int at;
    islog = in == IN_COUNT || in == IN_ANY || in == IN_ALL;
    *arr = -1; *dim = -1; *mask = -1;
    for (k = 0; k < A->n; k++) {
        char *kw;
        kw = A->kw[k];
        if ((kw[0] == 0 && k == 0) || strcmp(kw, islog ? "MASK" : "ARRAY") == 0) { if (*arr >= 0) return 0; *arr = k; }
        else if (strcmp(kw, "DIM") == 0) { if (*dim >= 0) return 0; *dim = k; }
        else if (!islog && strcmp(kw, "MASK") == 0) { if (*mask >= 0) return 0; *mask = k; }
        else if (kw[0] == 0 && k == 1) {
            if (!islog && f77_aex_first(A->from[k], A->to[k], &at) >= 0) *mask = k;
            else *dim = k;
        } else if (kw[0] == 0 && k == 2 && !islog) { if (*mask >= 0) return 0; *mask = k; }
        else return 0;
    }
    return *arr >= 0;
}

/* The rank of the array expression the text [from, to) is: its first
 * operand's (f77_aex_first), its triplets for a section.  Text-level. */
static int f77_text_rank(int from, int to) {
    int sy; int at; int i; int d; int r;
    sy = f77_aex_first(from, to, &at);
    if (sy < 0) return 0;
    i = at + (int)strlen(f77_sname[sy]);
    if (i >= to || lx_stmt[i] != '(') return f77_srank[sy];
    d = 0; r = 0;
    for (; i < to; i++) {
        if (lx_stmt[i] == '(') d = d + 1;
        else if (lx_stmt[i] == ')') { d = d - 1; if (d == 0) break; }
        else if (lx_stmt[i] == ':' && d == 1) {
            r = r + 1;
            /* lo:hi:st is one triplet */
            while (i + 1 < to && lx_stmt[i + 1] != ',' && lx_stmt[i + 1] != ')') {
                i = i + 1;
                if (lx_stmt[i] == '(') { int dd = 1; i = i + 1; while (i < to && dd > 0) { if (lx_stmt[i] == '(') dd++; else if (lx_stmt[i] == ')') dd--; if (dd > 0) i++; } }
            }
        }
    }
    return r;
}

/* A reduction with DIM of an array of rank 2 or more (F90 13.13.105 and
 * kin): an array of rank one less, each element the reduction along DIM
 * of the elements with the other subscripts its own -- MAXLOC and MINLOC
 * the location along DIM.  MAXLOC or MINLOC without DIM: a rank-1 array
 * of the location's subscripts (all 0 when no element is taken). */
static int f77_av_reddim(int in, F77Args *A) {
    int arr; int dim; int mask; int a; int m; int d; int rank; int k; int r;
    int ext[F77_MAX_RANK]; int cur[F77_MAX_RANK]; int full[F77_MAX_RANK];
    F77Loop lp[F77_MAX_RANK];
    F77Loop ld;
    char *fname;
    fname = in == IN_SUM ? "SUM" : in == IN_PRODUCT ? "PRODUCT" : in == IN_MAXVAL ? "MAXVAL" :
            in == IN_MINVAL ? "MINVAL" : in == IN_MAXLOC ? "MAXLOC" : in == IN_MINLOC ? "MINLOC" :
            in == IN_COUNT ? "COUNT" : in == IN_ANY ? "ANY" : "ALL";
    if (!f77_red_roles(in, A, &arr, &dim, &mask)) return -2;
    a = f77_av_operand(A->from[arr], A->to[arr]);
    if (a < 0) return -1;
    rank = f77_srank[a];
    m = -1;
    if (mask >= 0) {
        int mval;
        if (!f77_av_mask(A->from[mask], A->to[mask], &m, &mval)) return -1;
        if (m < 0) { f77_error("MASK= here is a LOGICAL array"); return -1; }
    }
    if (dim < 0) {
        /* MAXLOC or MINLOC of the whole array: the location's subscripts */
        F77Red R;
        int n; int loc; int q;
        F77Loop la;
        n = f77_hid_size(a);
        f77_red_begin(&R, in, fname);
        f77_loop_begin(&la, f77_iconst(0), hi_emit(HI_ADDI, TY_INT, n, -1, -1, NULL), f77_iconst(1));
        {
            int p0; int p; int b_next; int x;
            p0 = hi_emit(HI_LOAD, TY_INT, la.idx, -1, 0, NULL);
            b_next = hir_new_block();
            p = f77_red_count(&R);
            if (m >= 0) {
                int b_do;
                b_do = hir_new_block();
                hi_emit(HI_BRC, TY_VOID, f77_av_mask_at(m, -1, p0), b_do, b_next, NULL);
                f77_cur_blk_live = 0;
                f77_begin_blk(b_do);
            }
            x = f77_load_at(f77_hid_elem_p(a, p0), f77_mty(a));
            f77_red_take(&R, x, ex_ty, ex_hi, f77_slog[a], p, b_next);
            f77_goto_blk(b_next);
            f77_begin_blk(b_next);
        }
        f77_loop_end(&la);
        loc = f77_red_end(&R);
        ext[0] = f77_iconst(rank);
        r = f77_temp_array(TY_INT, 0, 0, 4, 1, ext);
        f77_shcount[r] = rank;
        /* ordinal p (from 1; 0: none) to subscripts: q = p - 1 split by
         * the extents, each + 1 -- all 0 for none */
        q = hi_emit(HI_ADDI, TY_INT, loc, -1, -1, NULL);
        for (k = 0; k < rank; k++) {
            int e; int sub; int i1;
            e = f77_hid_ext(a, k);
            if (k + 1 < rank) sub = hi_emit(HI_REM, TY_INT, q, e, 0, NULL);
            else sub = q;
            sub = f77_select(hi_emit(HI_SEQ, TY_INT, loc, f77_iconst(0), 0, NULL), f77_iconst(-1), sub);
            i1 = f77_iconst(k + 1);
            hi_emit(HI_STORE, TY_INT, f77_elem_addr(r, &i1, 1), hi_emit(HI_ADDI, TY_INT, sub, -1, 1, NULL), 0, NULL);
            if (k + 1 < rank) q = hi_emit(HI_DIV, TY_INT, q, e, 0, NULL);
        }
        return r;
    }
    d = f77_av_int(A->from[dim], A->to[dim], "DIM");
    if (h_kind[d] != HI_ICONST) { f77_error("DIM= of a reduction of an array of rank above 1 is supported only as a constant"); return -1; }
    d = h_val[d];
    if (d < 1 || d > rank) { f77_error("DIM= of a reduction is outside the array's rank"); return -1; }
    for (k = 0; k < rank; k++) if (k != d - 1) ext[k < d - 1 ? k : k - 1] = f77_hid_ext(a, k);
    {
        int rty; int rlog;
        /* the result's type: the element's; LOGICAL for ANY ALL; INTEGER
         * for COUNT MAXLOC MINLOC */
        rty = f77_sty[a]; rlog = f77_slog[a];
        if (in == IN_COUNT || in == IN_MAXLOC || in == IN_MINLOC) { rty = TY_INT; rlog = 0; }
        if (in == IN_ANY || in == IN_ALL) { rty = TY_INT; rlog = 1; }
        r = f77_temp_array(rty, rlog, 0, f77_tysize(rty), rank - 1, ext);
    }
    for (k = rank - 2; k >= 0; k--) f77_loop_begin(&lp[k], f77_iconst(1), ext[k], f77_iconst(1));
    for (k = 0; k < rank - 1; k++) cur[k] = hi_emit(HI_LOAD, TY_INT, lp[k].idx, -1, 0, NULL);
    {
        F77Red R;
        int v; int vhi; int vty;
        f77_red_begin(&R, in, fname);
        f77_loop_begin(&ld, f77_iconst(1), f77_hid_ext(a, d - 1), f77_iconst(1));
        {
            int i; int p; int b_next; int x;
            i = hi_emit(HI_LOAD, TY_INT, ld.idx, -1, 0, NULL);
            for (k = 0; k < rank; k++) {
                if (k == d - 1) full[k] = i;
                else full[k] = cur[k < d - 1 ? k : k - 1];
            }
            b_next = hir_new_block();
            p = f77_red_count(&R);
            if (m >= 0) {
                int b_do;
                b_do = hir_new_block();
                hi_emit(HI_BRC, TY_VOID, hi_emit(HI_LOAD, TY_INT, f77_elem_addr(m, full, rank), -1, 0, NULL), b_do, b_next, NULL);
                f77_cur_blk_live = 0;
                f77_begin_blk(b_do);
            }
            x = f77_load_at(f77_elem_addr(a, full, rank), f77_mty(a));
            f77_red_take(&R, x, ex_ty, ex_hi, f77_slog[a], p, b_next);
            f77_goto_blk(b_next);
            f77_begin_blk(b_next);
        }
        f77_loop_end(&ld);
        v = f77_red_end(&R);
        vty = ex_ty; vhi = ex_hi;
        f77_store_at(f77_elem_addr(r, cur, rank - 1), f77_mty(r), v, vty, vhi);
    }
    for (k = 0; k < rank - 1; k++) f77_loop_end(&lp[k]);
    return r;
}

/* Is the reference whose name is the text [b, open), its '(' at open, an
 * array-valued intrinsic -- not shadowed by an array, a dummy, an
 * EXTERNAL, a procedure of the file or a module's? */
static int f77_av_kind(int b, int open) {
    char nm[F77_MAX_NAME];
    int sy; int n;
    n = open - b;
    if (n <= 0 || n >= F77_MAX_NAME) return AV_NONE;
    memcpy(nm, lx_stmt + b, (size_t)n);
    nm[n] = 0;
    sy = f77_sym_find(nm);
    if (sy >= 0 && f77_srank[sy] == 0 && f77_sme[sy] >= 0) {
        /* a USEd FUNCTION, array-valued (through a generic it is
         * refused at the call: which specific is picked is known only
         * once the actuals are parsed) */
        int e;
        e = f77_sme[sy];
        if (f77_me_kind[e] == F77_ME_PROC && f77_me_rrank[e] > 0) return AV_UFUNC;
        if (f77_me_kind[e] == F77_ME_GENERIC && f77_generic_all(e, 0)) return AV_UFUNC;
    }
    if (sy < 0 || (f77_srank[sy] == 0 && !f77_sarg[sy])) {
        int u;
        u = f77_find_func(nm);
        if (u >= 0 && (u != f77_cur_unit || f77_uresult[u][0]) && f77_urrank[u] > 0) return AV_UFUNC;
    }
    if (sy >= 0 && (f77_srank[sy] > 0 || f77_sarg[sy] || f77_sexternal[sy] || f77_sty[sy] == TY_CHAR ||
                    f77_sme[sy] >= 0 || f77_slink[sy])) return AV_NONE;
    if (f77_find_func(nm) >= 0 || f77_find_unit(nm) >= 0 || f77_stf_find(nm) >= 0) return AV_NONE;
    if (strcmp(nm, "MATMUL") == 0) return AV_MATMUL;
    if (strcmp(nm, "TRANSPOSE") == 0) return AV_TRANSPOSE;
    if (strcmp(nm, "RESHAPE") == 0) return AV_RESHAPE;
    if (strcmp(nm, "SPREAD") == 0) return AV_SPREAD;
    if (strcmp(nm, "SHAPE") == 0) return AV_SHAPE;
    if (strcmp(nm, "PACK") == 0) return AV_PACK;
    if (strcmp(nm, "UNPACK") == 0) return AV_UNPACK;
    if (strcmp(nm, "CSHIFT") == 0) return AV_CSHIFT;
    if (strcmp(nm, "EOSHIFT") == 0) return AV_EOSHIFT;
    if (strcmp(nm, "TRANSFER") == 0) {
        /* an array when there is a SIZE, or the MOLD is an array: a
         * constructor, or an array's name alone */
        F77Args a;
        int k; int mf; int mt;
        if (!f77_args_at(open, &a)) return AV_NONE;
        mf = -1; mt = -1;
        for (k = 0; k < a.n; k++) {
            if (strcmp(a.kw[k], "SIZE") == 0 || (a.kw[k][0] == 0 && k == 2)) return AV_TRANSFER;
            if (strcmp(a.kw[k], "MOLD") == 0 || (a.kw[k][0] == 0 && k == 1)) { mf = a.from[k]; mt = a.to[k]; }
        }
        if (mf < 0) return AV_NONE;
        if (mt - mf >= 2 && lx_stmt[mf] == '(' && lx_stmt[mf + 1] == '/') return AV_TRANSFER;
        return f77_text_rank(mf, mt) > 0 ? AV_TRANSFER : AV_NONE;
    }
    if (f77_red_in(nm) != IN_NONE) {
        F77Args a;
        int in; int arr; int dim; int mask;
        in = f77_red_in(nm);
        if (!f77_args_at(open, &a) || !f77_red_roles(in, &a, &arr, &dim, &mask)) return AV_NONE;
        if (dim >= 0 && f77_text_rank(a.from[arr], a.to[arr]) >= 2) return AV_REDDIM;
        if (dim < 0 && (in == IN_MAXLOC || in == IN_MINLOC)) return AV_REDDIM;
        return AV_NONE;
    }
    if (strcmp(nm, "LBOUND") == 0 || strcmp(nm, "UBOUND") == 0) {
        F77Args a;
        if (!f77_args_at(open, &a)) return AV_NONE;
        if (a.n == 1 && (a.kw[0][0] == 0 || strcmp(a.kw[0], "ARRAY") == 0))
            return nm[0] == 'L' ? AV_LBOUND : AV_UBOUND;
    }
    return AV_NONE;
}

/* The leftmost innermost array-valued reference or constructor in the
 * text [from, to): its kind, the offset of its start, past its ')'. */
/* An implied DO `(items, V = e1, e2 [, e3])` whose '(' is at text offset
 * i: the offset its control starts at, else -1.  Its items are evaluated
 * once for each value of V, so what is hoisted out of them is hoisted
 * inside the loop (f77_implied_do), not to the statement's front: the
 * scans for array-valued text step over the items and go on at the
 * control, which is evaluated once, where the statement is. */
static int f77_implied_do_spans(int open, int *close_off, int *eq_off, int *items_off, int *ctl_off);
static int f77_ido_ctl(int i) {
    int close; int eq; int items; int ctl;
    if (i > 0 && (lx_isalpha(lx_stmt[i - 1]) || lx_isdigit(lx_stmt[i - 1]) || lx_stmt[i - 1] == '_')) return -1;
    if (i + 1 < lx_stmt_len && lx_stmt[i + 1] == '/') return -1;
    if (!f77_implied_do_spans(i, &close, &eq, &items, &ctl)) return -1;
    return ctl;
}

static int f77_av_find(int from, int to, int *b, int *close) {
    int i; int k;
    i = from;
    while (i < to) {
        if (lx_stmt[i] == '\'') {
            i = i + 1;
            while (i < to && lx_stmt[i] != '\'') i = i + 1;
            i = i + 1;
            continue;
        }
        if (lx_stmt[i] == '(' && (k = f77_ido_ctl(i)) >= 0 && k <= to) { i = k; continue; }
        if (lx_stmt[i] == '(' && i + 1 < to && lx_stmt[i + 1] == '/') {
            int c;
            c = f77_match_paren(i);
            k = f77_av_find(i + 2, c - 2, b, close);
            if (k != AV_NONE) return k;
            *b = i;
            *close = c;
            return AV_ACON;
        }
        if (lx_isalpha(lx_stmt[i]) && f77_name_starts(i, from)) {
            int st;
            st = i;
            while (i < to && (lx_isalpha(lx_stmt[i]) || lx_isdigit(lx_stmt[i]) || lx_stmt[i] == '_')) i = i + 1;
            if (i < to && lx_stmt[i] == '(' && (k = f77_av_kind(st, i)) != AV_NONE) {
                int c; int k2;
                c = f77_match_paren(i);
                k2 = f77_av_find(i + 1, c - 1, b, close);
                if (k2 != AV_NONE) return k2;
                *b = st;
                *close = c;
                return k;
            }
            continue;
        }
        i = i + 1;
    }
    return AV_NONE;
}

/* Does the text [from, to) hold exactly array sy named at from, whole or
 * as a section? */
static int f77_text_is_operand(int sy, int from, int to) {
    int i;
    i = from + (int)strlen(f77_sname[sy]);
    if (i == to) return 1;
    return i < to && lx_stmt[i] == '(' && f77_match_paren(i) == to;
}

/* An array argument of an array-valued intrinsic, the text [from, to): a
 * hidden array over it, lower bounds 1.  An array or a section is reached
 * where it is, through a descriptor; any other array expression is
 * evaluated into a temporary first, in 16-byte slots (its type is known
 * only once an element is parsed). */
static int f77_av_operand(int from, int to) {
    int sy; int at; int e; int nt; int k;
    int ext[F77_MAX_RANK];
    sy = f77_aex_first(from, to, &at);
    if (sy < 0) { f77_error("an array-valued intrinsic needs an array argument here"); return -1; }
    if (at == from && f77_text_is_operand(sy, from, to) && !f77_paren_has_vecsub_at(at + (int)strlen(f77_sname[sy]))) {
        int d;
        int saved;
        saved = f77_naa;
        f77_scan_from(at);
        f77_tok();
        if (lx_t == T_LP) {
            f77_tok();
            f77_aa_section(sy);
            e = f77_act_aa;
            if (e < 0) { f77_naa = saved; return -1; }
            nt = 0;
            for (k = 0; k < f77_srank[sy]; k++) nt = nt + (f77_aa_trip[e][k] ? 1 : 0);
        } else {
            e = f77_aa_new(sy);
            if (e < 0) return -1;
            nt = f77_srank[sy];
        }
        {
            /* the operand's extents, constants where they are */
            int j;
            j = 0;
            for (k = 0; k < f77_srank[sy] && j < F77_MAX_RANK; k++) {
                int lo; int hi;
                if (f77_aa_sec[e]) { if (f77_aa_trip[e][k]) ext[j++] = f77_aa_ext[e][k]; continue; }
                f77_dim_bounds(sy, k, &lo, &hi);
                ext[j++] = hi >= 0 ? f77_extent(lo, hi, f77_iconst(1)) : f77_iconst(-1);   /* -1: not known */
            }
        }
        d = f77_aa_desc(e, nt);
        f77_naa = saved;
        d = f77_hidden_array(f77_sty[sy], f77_slog[sy], f77_snar[sy], nt, d);
        f77_char_like(d, sy);
        f77_hid_note_ext(d, nt, ext);
        return d;
    }
    {
        /* the type, and a CHARACTER element's length, are known once an
         * element is parsed: the temporary is allocated at the first --
         * 16-byte slots, or the length of a CHARACTER value */
        int n; int base; int pos; int bslot; int lslot; int args[3];
        F77AexSave asv;
        int ty; int log; int esz; int clen; int dt;
        F77Loop lp[F77_MAX_RANK];
        nt = f77_aex_shape(sy, at, ext);
        if (nt <= 0) return -1;
        n = f77_iconst(1);
        for (k = 0; k < nt; k++) n = hi_emit(HI_MUL, TY_INT, n, ext[k], 0, NULL);
        bslot = f77_int_temp();
        hi_emit(HI_STORE, TY_INT, bslot, f77_iconst(0), 0, NULL);
        lslot = f77_int_temp();
        hi_emit(HI_STORE, TY_INT, lslot, f77_iconst(0), 0, NULL);
        pos = f77_int_temp();
        hi_emit(HI_STORE, TY_INT, pos, f77_iconst(0), 0, NULL);
        for (k = nt - 1; k >= 0; k--)
            f77_loop_begin(&lp[k], f77_iconst(0), hi_emit(HI_ADDI, TY_INT, ext[k], -1, -1, NULL), f77_iconst(1));
        {
            int c[8];
            for (k = 0; k < nt; k++) c[k] = hi_emit(HI_LOAD, TY_INT, lp[k].idx, -1, 0, NULL);
            f77_aex_enter(&asv, nt, c, ext);
        }
        {
            int v; int vhi; int vlen; int p; int at2; int b_new; int b_go;
            v = f77_expr_at(from, to);
            ty = ex_ty; vhi = ex_hi; log = ex_log; vlen = ex_len; clen = ex_clen;
            dt = ty == TY_DERIVED ? ex_dt : -1;
            esz = ty == TY_CHAR ? vlen : ty == TY_DERIVED ? f77_iconst(f77_dt_size[dt]) : f77_iconst(16);
            b_new = hir_new_block(); b_go = hir_new_block();
            hi_emit(HI_BRC, TY_VOID, hi_emit(HI_SEQ, TY_INT, hi_emit(HI_LOAD, TY_INT, bslot, -1, 0, NULL), f77_iconst(0), 0, NULL),
                    b_new, b_go, NULL);
            f77_cur_blk_live = 0;
            f77_begin_blk(b_new);
            args[0] = f77_iconst(0);
            args[1] = hi_emit(HI_MUL, TY_INT, n, esz, 0, NULL);
            args[2] = f77_iconst(0);
            hi_emit(HI_STORE, TY_INT, bslot, f77_call_i("f77_allocate", 3, args), 0, NULL);
            hi_emit(HI_STORE, TY_INT, lslot, esz, 0, NULL);
            f77_goto_blk(b_go);
            f77_begin_blk(b_go);
            p = hi_emit(HI_LOAD, TY_INT, pos, -1, 0, NULL);
            at2 = hi_emit(HI_ADD, HL_ADDR_TY, hi_emit(HI_LOAD, TY_INT, bslot, -1, 0, NULL),
                          hi_emit(HI_MUL, TY_INT, p, esz, 0, NULL), 0, NULL);
            if (ty == TY_CHAR) f77_char_assign(at2, vlen, v, vlen);
            else if (ty == TY_DERIVED) f77_copy_n(at2, f77_dcx_arg(v), esz);
            else f77_store_at(at2, ty, v, ty, vhi);
            hi_emit(HI_STORE, TY_INT, pos, hi_emit(HI_ADDI, TY_INT, p, -1, 1, NULL), 0, NULL);
        }
        f77_aex_leave(&asv);
        for (k = 0; k < nt; k++) f77_loop_end(&lp[k]);
        base = hi_emit(HI_LOAD, TY_INT, bslot, -1, 0, NULL);
        f77_tfree_push(base);
        if (ty == TY_CHAR) {
            k = f77_hidden_array(TY_CHAR, 0, 0, nt, f77_run_desc(base, nt, ext, 1));
            f77_slen[k] = clen;
            f77_slenv[k] = clen >= 0 ? -1 : hi_emit(HI_LOAD, TY_INT, lslot, -1, 0, NULL);
        } else if (ty == TY_DERIVED) {
            k = f77_hidden_array(TY_DERIVED, 0, 0, nt, f77_run_desc(base, nt, ext, 1));
            f77_sdt[k] = dt;
        } else k = f77_hidden_array(ty, log, 0, nt, f77_run_desc(base, nt, ext, 16 / f77_tysize(ty)));
        f77_hid_note_ext(k, nt, ext);
        return k;
    }
}

/* A constructor's values (Fortran 90), the text [b, close): each pushed
 * to a run-time vector (libf77's f77_vec), its implied-DOs run as I/O's
 * are.  They agree in type (F90 4.5).  An array among them (which F90
 * flattens) is refused. */
static int f77_avc_h;
static int f77_avc_slot;
static int f77_avc_ty;
static int f77_avc_log;
static int f77_avc_n;        /* values, or -1 once an implied-DO makes the number dynamic */
static int f77_avc_clen;     /* CHARACTER values: the first's constant length, -1 unknown, -2 none yet */
static int f77_avc_lslot;    /* ... and their length at run time */
static int f77_avc_dt;       /* structures: their type */
static void f77_avc_item(void);
static void f77_avc_items(int items_off, int ctl_off) {
    int tail;
    tail = lx_stmt_len - ctl_off;        /* an item's own implied DO may move the text */
    f77_scan_from(items_off);
    for (;;) {
        f77_avc_item();
        if (lx_t != T_COMMA) break;
        if ((int)(lx_rts - lx_stmt) >= lx_stmt_len - tail - 1) break;
        f77_tok();
        if ((int)(lx_rts - lx_stmt) >= lx_stmt_len - tail) break;
    }
}
static void f77_avc_value(int v);
static void f77_avc_item(void) {
    int c;
    if (lx_t == T_LP && f77_implied_do(f77_avc_items)) { f77_avc_n = -1; return; }
    if (f77_acon_flatten(f77_avc_value, &c)) {
        f77_avc_n = (f77_avc_n >= 0 && c >= 0) ? f77_avc_n + c : -1;
        return;
    }
    if (f77_avc_n >= 0) f77_avc_n = f77_avc_n + 1;
    f77_avc_value(f77_expr());
}

/* One value of a constructor in an expression, as f77_expr left it:
 * pushed to the vector. */
static void f77_avc_value(int v) {
    int vhi; int args[2];
    vhi = ex_hi;
    if (f77_avc_ty < 0) { f77_avc_ty = ex_ty; f77_avc_log = ex_log; f77_avc_dt = ex_ty == TY_DERIVED ? ex_dt : -1; }
    else if (ex_ty != f77_avc_ty || ex_log != f77_avc_log || (ex_ty == TY_DERIVED && ex_dt != f77_avc_dt)) {
        f77_error("the values of an array constructor differ in type");
        return;
    }
    if (ex_ty == TY_DERIVED) {
        /* a structure: its bytes */
        int a3[3];
        a3[0] = f77_avc_h; a3[1] = f77_dcx_arg(v); a3[2] = f77_iconst(f77_dt_size[ex_dt]);
        f77_call_i("f77_vec_pushn", 3, a3);
        return;
    }
    if (ex_ty == TY_CHAR) {
        /* of one length (F90 4.5): the first's, each pushed at it */
        int a3[3];
        if (f77_avc_clen == -2) f77_avc_clen = ex_clen;
        else if (f77_avc_clen >= 0 && ex_clen >= 0 && ex_clen != f77_avc_clen) {
            f77_error("the values of an array constructor differ in length");
            f77_avc_clen = -1;
            return;
        }
        hi_emit(HI_STORE, TY_INT, f77_avc_lslot, ex_len, 0, NULL);
        a3[0] = f77_avc_h; a3[1] = v; a3[2] = ex_len;
        f77_call_i("f77_vec_pushn", 3, a3);
        return;
    }
    f77_store_at(f77_avc_slot, ex_ty, v, ex_ty, vhi);
    args[0] = f77_avc_h;
    args[1] = f77_avc_slot;
    f77_call_i("f77_vec_push", 2, args);
}

static int f77_av_acon(int b, int close) {
    int sh; int ss; int st; int sl; int sn;
    int args[1];
    int n; int base; int s; int esz; int sc; int sls; int sd;
    sh = f77_avc_h; ss = f77_avc_slot; st = f77_avc_ty; sl = f77_avc_log; sn = f77_avc_n;
    sc = f77_avc_clen; sls = f77_avc_lslot; sd = f77_avc_dt;
    f77_avc_h = f77_call_i("f77_vec_new", 0, args);
    f77_avc_slot = f77_char_temp(16);
    f77_avc_clen = -2;
    f77_avc_lslot = f77_int_temp();
    hi_emit(HI_STORE, TY_INT, f77_avc_lslot, f77_iconst(0), 0, NULL);
    f77_avc_ty = -1;
    f77_avc_log = 0;
    f77_avc_n = 0;
    f77_scan_from(b + 2);
    if (!(lx_t == T_SLASH && (int)(lx_rts - lx_stmt) == close - 2)) {
        int len0;
        len0 = lx_stmt_len;
        for (;;) {
            f77_avc_item();
            if (lx_t != T_COMMA) break;
            f77_tok();
        }
        close = close + (lx_stmt_len - len0);        /* an implied DO's items hoist in place */
    }
    if ((int)(lx_rts - lx_stmt) != close - 2) f77_error("expected /) after an array constructor");
    args[0] = f77_avc_h;
    n = f77_call_i("f77_vec_count", 1, args);
    base = f77_call_i("f77_vec_take", 1, args);
    f77_tfree_push(base);
    if (f77_avc_ty < 0) f77_avc_ty = TY_INT;     /* (/ /): no values */
    if (f77_avc_ty == TY_CHAR) {
        s = f77_hidden_array(TY_CHAR, 0, 0, 1, f77_run_desc(base, 1, &n, 1));
        f77_slen[s] = f77_avc_clen;
        f77_slenv[s] = f77_avc_clen >= 0 ? -1 : hi_emit(HI_LOAD, TY_INT, f77_avc_lslot, -1, 0, NULL);
    } else if (f77_avc_ty == TY_DERIVED) {
        s = f77_hidden_array(TY_DERIVED, 0, 0, 1, f77_run_desc(base, 1, &n, 1));
        f77_sdt[s] = f77_avc_dt;
    } else {
        esz = f77_tysize(f77_avc_ty);
        s = f77_hidden_array(f77_avc_ty, f77_avc_log, 0, 1, f77_run_desc(base, 1, &n, 16 / esz));
    }
    f77_shcount[s] = f77_avc_n;
    f77_avc_h = sh; f77_avc_slot = ss; f77_avc_ty = st; f77_avc_log = sl; f77_avc_n = sn;
    f77_avc_clen = sc; f77_avc_lslot = sls; f77_avc_dt = sd;
    return s;
}

/* The balanced type of two numeric types, as f77_balance makes it. */
static int f77_bal_ty(int a, int b) {
    if (a == b) return a;
    if (a == TY_DCPLX || b == TY_DCPLX) return TY_DCPLX;
    if ((a == TY_CPLX && b == TY_DOUBLE) || (a == TY_DOUBLE && b == TY_CPLX)) return TY_DCPLX;
    if (a == TY_CPLX || b == TY_CPLX) return TY_CPLX;
    if (a == TY_DOUBLE || b == TY_DOUBLE) return TY_DOUBLE;
    if (a == TY_FLOAT || b == TY_FLOAT) return TY_FLOAT;
    return TY_INT;
}

/* The scalar argument the text [from, to) is, as an INTEGER. */
static int f77_av_int(int from, int to, char *what) {
    int v;
    static char m[120];
    v = f77_expr_at(from, to);
    if (ex_ty != TY_INT || ex_log) { sprintf(m, "%s needs an INTEGER", what); f77_error(m); return f77_iconst(0); }
    return v;
}

/* MATMUL (F90 13.13.67): the sum over k of A(i,k)*B(k,j) in order of k,
 * from 0 of the result's type -- the balanced type of the two -- or for
 * LOGICAL arrays the .OR. of A(i,k) .AND. B(k,j).  A vector times a
 * matrix and a matrix times a vector are rank 1. */
static int f77_av_matmul(int sa, int sb) {
    int ra; int rb; int rty; int rlog; int r; int esz;
    int ext[2]; int n; int m; int p;
    int acc; int k;
    F77Loop li; F77Loop lj; F77Loop lk;
    ra = f77_srank[sa]; rb = f77_srank[sb];
    if (!((ra == 2 && rb == 2) || (ra == 1 && rb == 2) || (ra == 2 && rb == 1))) {
        f77_error("MATMUL needs a matrix and a matrix, or a matrix and a vector");
        return -1;
    }
    if (f77_slog[sa] != f77_slog[sb]) { f77_error("MATMUL of a LOGICAL and a numeric array"); return -1; }
    rlog = f77_slog[sa];
    rty = rlog ? TY_INT : f77_bal_ty(f77_sty[sa], f77_sty[sb]);
    esz = f77_tysize(rty);
    n = ra == 2 ? f77_hid_ext(sa, 0) : f77_iconst(1);
    m = ra == 2 ? f77_hid_ext(sa, 1) : f77_hid_ext(sa, 0);
    p = rb == 2 ? f77_hid_ext(sb, 1) : f77_iconst(1);
    if (ra == 2 && rb == 2) { ext[0] = n; ext[1] = p; r = 2; }
    else if (ra == 1) { ext[0] = p; r = 1; }
    else { ext[0] = n; r = 1; }
    k = f77_temp_array(rty, rlog, 0, esz, r, ext);
    acc = f77_char_temp(16);
    f77_loop_begin(&lj, f77_iconst(1), p, f77_iconst(1));
    f77_loop_begin(&li, f77_iconst(1), n, f77_iconst(1));
    {
        int i; int j; int zhi; int z;
        i = hi_emit(HI_LOAD, TY_INT, li.idx, -1, 0, NULL);
        j = hi_emit(HI_LOAD, TY_INT, lj.idx, -1, 0, NULL);
        zhi = -1;
        z = f77_cvt(f77_iconst(0), &zhi, TY_INT, rty);
        f77_store_at(acc, rty, z, rty, zhi);
        f77_loop_begin(&lk, f77_iconst(1), m, f77_iconst(1));
        {
            int kk; int ia[2]; int ib[2]; int a; int ahi; int aty; int b; int bhi; int bty; int c; int chi; int t; int thi;
            kk = hi_emit(HI_LOAD, TY_INT, lk.idx, -1, 0, NULL);
            if (ra == 2) { ia[0] = i; ia[1] = kk; } else ia[0] = kk;
            if (rb == 2) { ib[0] = kk; ib[1] = j; } else ib[0] = kk;
            a = f77_load_at(f77_elem_addr(sa, ia, ra), f77_mty(sa)); ahi = ex_hi; aty = ex_ty;
            b = f77_load_at(f77_elem_addr(sb, ib, rb), f77_mty(sb)); bhi = ex_hi; bty = ex_ty;
            c = f77_load_at(acc, rty); chi = ex_hi;
            if (rlog) {
                t = hi_emit(HI_OR, TY_INT, c, hi_emit(HI_AND, TY_INT, a, b, 0, NULL), 0, NULL);
                thi = -1;
            } else {
                t = f77_binop(T_STAR, a, aty, ahi, b, bty, bhi);
                thi = ex_hi;
                t = f77_binop(T_PLUS, c, rty, chi, t, ex_ty, thi);
                thi = ex_hi;
            }
            f77_store_at(acc, rty, t, rty, thi);
        }
        f77_loop_end(&lk);
        {
            int ir[2]; int v; int vhi;
            if (r == 2) { ir[0] = i; ir[1] = j; } else ir[0] = ra == 1 ? j : i;
            v = f77_load_at(acc, rty); vhi = ex_hi;
            f77_store_at(f77_elem_addr(k, ir, r), rty, v, rty, vhi);
        }
    }
    f77_loop_end(&li);
    f77_loop_end(&lj);
    return k;
}

/* SHAPE, LBOUND, UBOUND without DIM: rank-1 INTEGER arrays of one value
 * per dimension -- a section's lower bounds 1 and upper bounds its
 * extents, an array's its declared ones (1 and 0 for a dimension of no
 * elements).  SHAPE of a scalar has no elements. */
static int f77_av_bounds(int av, F77Args *A) {
    int sy; int at; int nt; int sec; int k; int r;
    int lo[F77_MAX_RANK]; int hi[F77_MAX_RANK]; int ext[1];
    if (A->n != 1) return -2;
    sy = f77_aex_first(A->from[0], A->to[0], &at);
    if (sy < 0) {
        if (av != AV_SHAPE) return -2;
        ext[0] = f77_iconst(0);
        r = f77_temp_array(TY_INT, 0, 0, 4, 1, ext);
        f77_shcount[r] = 0;
        return r;
    }
    if (!(at == A->from[0] && f77_text_is_operand(sy, A->from[0], A->to[0]))) {
        int s;
        if (av != AV_SHAPE) { f77_error("LBOUND and UBOUND need an array or a section"); return -1; }
        s = f77_av_operand(A->from[0], A->to[0]);
        if (s < 0) return -1;
        nt = f77_srank[s];
        for (k = 0; k < nt; k++) { lo[k] = f77_iconst(1); hi[k] = f77_hid_ext(s, k); }
        sec = 1;
    } else {
        f77_scan_from(at);
        f77_tok();
        sec = lx_t == T_LP;
        nt = 0;
        if (sec) {
            int idx[F77_MAX_RANK]; int trip[F77_MAX_RANK]; int st[F77_MAX_RANK];
            int l[F77_MAX_RANK]; int h[F77_MAX_RANK];
            f77_tok();
            if (f77_section_subs(sy, idx, trip, l, h, st) < 0) return -1;
            for (k = 0; k < f77_srank[sy]; k++)
                if (trip[k]) { lo[nt] = f77_iconst(1); hi[nt] = f77_extent(l[k], h[k], st[k]); nt = nt + 1; }
        } else {
            nt = f77_srank[sy];
            for (k = 0; k < nt; k++) {
                int e; int ne;
                f77_dim_bounds(sy, k, &lo[k], &hi[k]);
                if (hi[k] < 0) { f77_error("an assumed-size array has no shape"); return -1; }
                e = f77_extent(lo[k], hi[k], f77_iconst(1));
                if (av == AV_SHAPE) { lo[k] = f77_iconst(1); hi[k] = e; continue; }
                ne = hi_emit(HI_SGT, TY_INT, e, f77_iconst(0), 0, NULL);
                lo[k] = f77_select(ne, lo[k], f77_iconst(1));
                hi[k] = f77_select(ne, hi[k], f77_iconst(0));
            }
        }
    }
    ext[0] = f77_iconst(nt);
    r = f77_temp_array(TY_INT, 0, 0, 4, 1, ext);
    f77_shcount[r] = nt;
    for (k = 0; k < nt; k++) {
        int i1;
        i1 = f77_iconst(k + 1);
        hi_emit(HI_STORE, TY_INT, f77_elem_addr(r, &i1, 1), av == AV_LBOUND ? lo[k] : hi[k], 0, NULL);
    }
    return r;
}

/* RESHAPE(SOURCE, SHAPE [, PAD]) (F90 13.13.90): SOURCE's elements in
 * array element order, then PAD's over and over.  SHAPE's size is the
 * result's rank, so it must be known here: a constructor's values, SHAPE
 * or the bounds of an array, or a declared array of constant size.  ORDER
 * is refused. */
static int f77_av_reshape(F77Args *A) {
    int isrc; int ishp; int ipad; int iord; int src; int shp; int pad; int nr; int n; int ns; int np; int k; int r;
    int ext[F77_MAX_RANK];
    int extf; int subf; int dsub[F77_MAX_RANK];
    F77Loop lp;
    isrc = -1; ishp = -1; ipad = -1; iord = -1;
    for (k = 0; k < A->n; k++) {
        if ((A->kw[k][0] == 0 && k == 0) || strcmp(A->kw[k], "SOURCE") == 0) isrc = k;
        else if ((A->kw[k][0] == 0 && k == 1) || strcmp(A->kw[k], "SHAPE") == 0) ishp = k;
        else if ((A->kw[k][0] == 0 && k == 2) || strcmp(A->kw[k], "PAD") == 0) ipad = k;
        else if ((A->kw[k][0] == 0 && k == 3) || strcmp(A->kw[k], "ORDER") == 0) iord = k;
        else return -2;
    }
    if (isrc < 0 || ishp < 0) return -2;
    nr = -1;
    {
        int sy; int at;
        sy = f77_aex_first(A->from[ishp], A->to[ishp], &at);
        if (sy >= 0 && f77_srank[sy] == 1 && at == A->from[ishp] && at + (int)strlen(f77_sname[sy]) == A->to[ishp]) {
            if (f77_shidden[sy]) nr = f77_shcount[sy];
            else if (!f77_sashape[sy] && !f77_salloc[sy] && f77_sextv[sy][0] < 0 && !f77_sassz[sy]) nr = f77_sext[sy][0];
        }
    }
    if (nr < 1 || nr > F77_MAX_RANK) { f77_error("RESHAPE's SHAPE must be an array of constant size, 1 to 7"); return -1; }
    src = f77_av_operand(A->from[isrc], A->to[isrc]);
    if (src < 0) return -1;
    shp = f77_av_operand(A->from[ishp], A->to[ishp]);
    if (shp < 0) return -1;
    if (f77_sty[shp] != TY_INT || f77_slog[shp]) { f77_error("RESHAPE's SHAPE is an INTEGER array of rank 1"); return -1; }
    n = f77_iconst(1);
    for (k = 0; k < nr; k++) {
        int i1; int e;
        i1 = f77_iconst(k + 1);
        e = hi_emit(HI_LOAD, TY_INT, f77_elem_addr(shp, &i1, 1), -1, 0, NULL);
        ext[k] = f77_select(hi_emit(HI_SGT, TY_INT, e, f77_iconst(0), 0, NULL), e, f77_iconst(0));
        n = hi_emit(HI_MUL, TY_INT, n, ext[k], 0, NULL);
    }
    pad = -1;
    if (ipad >= 0) {
        pad = f77_av_operand(A->from[ipad], A->to[ipad]);
        if (pad < 0) return -1;
        if (!f77_arr_same_type(pad, src)) { f77_error("RESHAPE's PAD differs in type from its SOURCE"); return -1; }
        if (f77_sty[pad] == TY_CHAR && !f77_len_agrees(src, f77_slen[pad])) { f77_error("RESHAPE's PAD differs in length from its SOURCE"); return -1; }
    }
    r = f77_temp_like(src, nr, ext);
    extf = -1; subf = -1;
    if (iord >= 0) {
        /* ORDER, a permutation of 1..n: SOURCE's elements fill the result
         * with dimension ORDER(1) varying fastest.  Its values are known at
         * run time, so the extents and each element's subscripts go
         * through frame arrays indexed by them. */
        int ord; int c;
        ord = f77_av_operand(A->from[iord], A->to[iord]);
        if (ord < 0) return -1;
        if (f77_sty[ord] != TY_INT || f77_slog[ord] || f77_srank[ord] != 1) { f77_error("RESHAPE's ORDER is an INTEGER array of rank 1"); return -1; }
        if (f77_shidden[ord] && f77_shcount[ord] >= 0 && f77_shcount[ord] != nr) { f77_error("RESHAPE's ORDER has a value for each dimension of the result"); return -1; }
        if (f77_hconst(f77_hid_ext(ord, 0), &c) && c != nr) { f77_error("RESHAPE's ORDER has a value for each dimension of the result"); return -1; }
        extf = f77_char_temp(4 * nr);
        subf = f77_char_temp(4 * nr);
        for (k = 0; k < nr; k++) {
            int i1;
            hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, extf, -1, 4 * k, NULL), ext[k], 0, NULL);
            i1 = f77_iconst(k + 1);
            dsub[k] = hi_emit(HI_MUL, TY_INT, hi_emit(HI_ADDI, TY_INT, hi_emit(HI_LOAD, TY_INT, f77_elem_addr(ord, &i1, 1), -1, 0, NULL), -1, -1, NULL),
                              f77_iconst(4), 0, NULL);       /* (ORDER(k+1) - 1) * 4 */
        }
    }
    ns = f77_iconst(1);
    for (k = 0; k < f77_srank[src]; k++) ns = hi_emit(HI_MUL, TY_INT, ns, f77_hid_ext(src, k), 0, NULL);
    np = f77_iconst(1);
    if (pad >= 0) for (k = 0; k < f77_srank[pad]; k++) np = hi_emit(HI_MUL, TY_INT, np, f77_hid_ext(pad, k), 0, NULL);
    f77_loop_begin(&lp, f77_iconst(0), hi_emit(HI_ADDI, TY_INT, n, -1, -1, NULL), f77_iconst(1));
    {
        int p; int dst; int b_src; int b_pad; int b_join;
        p = hi_emit(HI_LOAD, TY_INT, lp.idx, -1, 0, NULL);
        if (iord < 0) dst = f77_hid_elem_p(r, p);
        else {
            int rem; int idx[F77_MAX_RANK];
            rem = p;
            for (k = 0; k < nr; k++) {
                int e;
                e = hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADD, HL_ADDR_TY, extf, dsub[k], 0, NULL), -1, 0, NULL);
                hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADD, HL_ADDR_TY, subf, dsub[k], 0, NULL),
                        hi_emit(HI_ADDI, TY_INT, hi_emit(HI_REM, TY_INT, rem, e, 0, NULL), -1, 1, NULL), 0, NULL);
                if (k + 1 < nr) rem = hi_emit(HI_DIV, TY_INT, rem, e, 0, NULL);
            }
            for (k = 0; k < nr; k++) idx[k] = hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, subf, -1, 4 * k, NULL), -1, 0, NULL);
            dst = f77_elem_addr(r, idx, nr);
        }
        b_src = hir_new_block(); b_pad = hir_new_block(); b_join = hir_new_block();
        hi_emit(HI_BRC, TY_VOID, hi_emit(HI_SLT, TY_INT, p, ns, 0, NULL), b_src, b_pad, NULL);
        f77_cur_blk_live = 0;
        f77_begin_blk(b_src);
        f77_copy_n(dst, f77_hid_elem_p(src, p), f77_esize_v(src));
        f77_goto_blk(b_join);
        f77_begin_blk(b_pad);
        if (pad >= 0)
            f77_copy_elem(r, dst, pad, f77_hid_elem_p(pad, hi_emit(HI_REM, TY_INT, hi_emit(HI_SUB, TY_INT, p, ns, 0, NULL), np, 0, NULL)));
        f77_goto_blk(b_join);
        f77_begin_blk(b_join);
    }
    f77_loop_end(&lp);
    return r;
}

/* SPREAD(SOURCE, DIM, NCOPIES) (F90 13.13.102): NCOPIES copies of SOURCE
 * along a new dimension DIM, a constant. */
static int f77_av_spread(F77Args *A) {
    int isrc; int idim; int inc; int d; int nc; int sy; int at; int src; int rs; int k; int r;
    int ext[F77_MAX_RANK];
    F77Loop lp[F77_MAX_RANK];
    int cur[F77_MAX_RANK]; int sidx[F77_MAX_RANK];
    isrc = -1; idim = -1; inc = -1;
    for (k = 0; k < A->n; k++) {
        if ((A->kw[k][0] == 0 && k == 0) || strcmp(A->kw[k], "SOURCE") == 0) isrc = k;
        else if ((A->kw[k][0] == 0 && k == 1) || strcmp(A->kw[k], "DIM") == 0) idim = k;
        else if ((A->kw[k][0] == 0 && k == 2) || strcmp(A->kw[k], "NCOPIES") == 0) inc = k;
        else return -2;
    }
    if (isrc < 0 || idim < 0 || inc < 0) return -2;
    d = f77_av_int(A->from[idim], A->to[idim], "DIM= of SPREAD");
    if (h_kind[d] != HI_ICONST) { f77_error("DIM= of SPREAD is supported only as a constant"); return -1; }
    d = h_val[d];
    nc = f77_av_int(A->from[inc], A->to[inc], "NCOPIES= of SPREAD");
    nc = f77_select(hi_emit(HI_SGT, TY_INT, nc, f77_iconst(0), 0, NULL), nc, f77_iconst(0));
    sy = f77_aex_first(A->from[isrc], A->to[isrc], &at);
    if (sy < 0) {
        /* a scalar SOURCE: NCOPIES of it */
        int v; int vhi; int ty; int log; int vlen;
        F77Loop l1;
        if (d != 1) { f77_error("DIM= of SPREAD of a scalar is 1"); return -1; }
        v = f77_expr_at(A->from[isrc], A->to[isrc]);
        ty = ex_ty; vhi = ex_hi; log = ex_log;
        ext[0] = nc;
        if (ty == TY_CHAR) r = f77_temp_char(ex_len, ex_clen, 1, ext);
        else if (ty == TY_DERIVED) { r = f77_temp_array(ty, 0, 0, f77_dt_size[ex_dt], 1, ext); f77_sdt[r] = ex_dt; }
        else r = f77_temp_array(ty, log, 0, f77_tysize(ty), 1, ext);
        vlen = ex_len;
        f77_loop_begin(&l1, f77_iconst(1), nc, f77_iconst(1));
        {
            int i1;
            i1 = hi_emit(HI_LOAD, TY_INT, l1.idx, -1, 0, NULL);
            f77_store_elem(r, f77_elem_addr(r, &i1, 1), v, ty, vhi, vlen);
        }
        f77_loop_end(&l1);
        return r;
    }
    src = f77_av_operand(A->from[isrc], A->to[isrc]);
    if (src < 0) return -1;
    rs = f77_srank[src];
    if (d < 1 || d > rs + 1) { f77_error("DIM= of SPREAD is outside 1 to the rank of SOURCE plus 1"); return -1; }
    if (rs + 1 > F77_MAX_RANK) { f77_error("too many dimensions"); return -1; }
    for (k = 0; k < rs + 1; k++) {
        if (k == d - 1) ext[k] = nc;
        else ext[k] = f77_hid_ext(src, k < d - 1 ? k : k - 1);
    }
    r = f77_temp_like(src, rs + 1, ext);
    for (k = rs; k >= 0; k--) f77_loop_begin(&lp[k], f77_iconst(1), ext[k], f77_iconst(1));
    for (k = 0; k < rs + 1; k++) cur[k] = hi_emit(HI_LOAD, TY_INT, lp[k].idx, -1, 0, NULL);
    for (k = 0; k < rs + 1; k++) {
        if (k == d - 1) continue;
        sidx[k < d - 1 ? k : k - 1] = cur[k];
    }
    f77_copy_n(f77_elem_addr(r, cur, rs + 1), f77_elem_addr(src, sidx, rs), f77_esize_v(src));
    for (k = 0; k <= rs; k++) f77_loop_end(&lp[k]);
    return r;
}

/* Evaluate the array-valued reference of kind av whose text is [b, close):
 * its hidden array, or -1. */
static int f77_text_replace(int b, int e, int s);
static int f77_av_eval(int av, int b, int close) {
    F77Args A;
    int open; int k; int s; int r;
    int ext[F77_MAX_RANK];
    if (av == AV_ACON) return f77_av_acon(b, close);
    if (av == AV_TRANSFER) {
        /* SOURCE's bytes in a heap temporary, freed with the statement's
         * (f77_transfer_actual), seen as an array of MOLD's type */
        int tmp; int nerr0; int n;
        nerr0 = f77_nerr;
        open = b;
        while (lx_stmt[open] != '(') open = open + 1;
        if (!f77_args_at(open, &A)) return -1;
        for (k = A.n - 1; k >= 0; k--) {
            /* a SOURCE that is an array expression other than an array or
             * a section, TRANSFER(R * 2, ...), and a MOLD that is one other
             * than an array's name, TRANSFER(X, A(1:2)): each evaluated to
             * a hidden array (the last first, so the first's text stays
             * where it was) */
            int sy; int at; int h; int src;
            src = (A.kw[k][0] == 0 && k == 0) || strcmp(A.kw[k], "SOURCE") == 0;
            if (!src && !((A.kw[k][0] == 0 && k == 1) || strcmp(A.kw[k], "MOLD") == 0)) continue;
            sy = f77_aex_first(A.from[k], A.to[k], &at);
            if (sy < 0) continue;
            if (src && at == A.from[k] && (f77_sty[sy] == TY_CHAR ? f77_text_is_char_operand(sy, A.from[k], A.to[k])
                                                                    : f77_text_is_operand(sy, A.from[k], A.to[k])))
                continue;
            if (!src && at == A.from[k] && A.to[k] - A.from[k] == (int)strlen(f77_sname[sy])) continue;
            h = f77_av_operand(A.from[k], A.to[k]);
            if (h < 0) return -1;
            f77_text_replace(A.from[k], A.to[k], h);
        }
        f77_scan_from(b);
        tmp = f77_transfer_actual();
        if (f77_nerr > nerr0) return -1;
        if (!f77_tr_arr || f77_tr_n < 0) { f77_error("a TRANSFER the compiler could not place (an f77 defect)"); return -1; }
        if (f77_tr_mty == TY_DERIVED) { f77_error("TRANSFER to a structure is not supported"); return -1; }
        n = f77_select(hi_emit(HI_SLT, TY_INT, f77_tr_n, f77_iconst(0), 0, NULL), f77_iconst(0), f77_tr_n);
        k = f77_hidden_array(f77_tr_mty, f77_tr_mlog, f77_tr_mnar, 1, f77_run_desc(tmp, 1, &n, 1));
        if (f77_tr_mty == TY_CHAR) f77_slen[k] = f77_tr_msz;
        f77_hid_note_ext(k, 1, &n);
        return k;
    }
    if (av == AV_UFUNC) {
        /* the call, its descriptor in the frame (room for any rank), the
         * result freed with the statement's temporaries */
        int desc; int saved; int nerr0;
        desc = f77_char_temp(4 + 8 * F77_MAX_RANK);
        saved = f77_afn_desc;
        f77_afn_desc = desc;
        f77_afn_rank = 0;
        nerr0 = f77_nerr;
        f77_scan_from(b);
        (void)f77_primary();                 /* the reference alone, not what follows it */
        if (f77_nerr == nerr0 && (int)(lx_rts - lx_stmt) != close && !(lx_t == T_EOF && close == lx_stmt_len))
            f77_error("an array-valued FUNCTION reference the compiler could not place");
        k = f77_afn_desc;
        f77_afn_desc = saved;
        if (f77_nerr > nerr0) return -1;
        if (k >= 0 || f77_afn_rank <= 0) { f77_error("an array-valued FUNCTION reference the compiler could not place"); return -1; }
        f77_tfree_push(hi_emit(HI_LOAD, TY_INT, desc, -1, 0, NULL));
        k = f77_hidden_array(ex_ty, ex_log, 0, f77_afn_rank, desc);
        if (ex_ty == TY_CHAR) f77_slen[k] = f77_afn_len;
        return k;
    }
    open = b;
    while (lx_stmt[open] != '(') open = open + 1;
    if (!f77_args_at(open, &A)) return -1;
    r = -2;
    if (av == AV_TRANSPOSE) {
        int i2[2]; int i1[2];
        F77Loop li; F77Loop lj;
        if (A.n != 1 || (A.kw[0][0] && strcmp(A.kw[0], "MATRIX") != 0)) goto badarg;
        s = f77_av_operand(A.from[0], A.to[0]);
        if (s < 0) return -1;
        if (f77_srank[s] != 2) { f77_error("TRANSPOSE needs an array of rank 2"); return -1; }
        ext[0] = f77_hid_ext(s, 1);
        ext[1] = f77_hid_ext(s, 0);
        r = f77_temp_like(s, 2, ext);
        f77_loop_begin(&lj, f77_iconst(1), ext[1], f77_iconst(1));
        f77_loop_begin(&li, f77_iconst(1), ext[0], f77_iconst(1));
        i1[0] = hi_emit(HI_LOAD, TY_INT, li.idx, -1, 0, NULL);
        i1[1] = hi_emit(HI_LOAD, TY_INT, lj.idx, -1, 0, NULL);
        i2[0] = i1[1]; i2[1] = i1[0];
        f77_copy_n(f77_elem_addr(r, i1, 2), f77_elem_addr(s, i2, 2), f77_esize_v(s));
        f77_loop_end(&li);
        f77_loop_end(&lj);
        return r;
    }
    if (av == AV_MATMUL) {
        int sa; int sb; int ia; int ib;
        ia = -1; ib = -1;
        for (k = 0; k < A.n; k++) {
            if ((A.kw[k][0] == 0 && k == 0) || strcmp(A.kw[k], "MATRIX_A") == 0) ia = k;
            else if ((A.kw[k][0] == 0 && k == 1) || strcmp(A.kw[k], "MATRIX_B") == 0) ib = k;
            else goto badarg;
        }
        if (ia < 0 || ib < 0) goto badarg;
        sa = f77_av_operand(A.from[ia], A.to[ia]);
        if (sa < 0) return -1;
        sb = f77_av_operand(A.from[ib], A.to[ib]);
        if (sb < 0) return -1;
        return f77_av_matmul(sa, sb);
    }
    if (av == AV_REDDIM) {
        char nm[F77_MAX_NAME];
        int n;
        n = open - b;
        memcpy(nm, lx_stmt + b, (size_t)n);
        nm[n] = 0;
        r = f77_av_reddim(f77_red_in(nm), &A);
    }
    else if (av == AV_PACK) r = f77_av_pack(&A);
    else if (av == AV_UNPACK) r = f77_av_unpack(&A);
    else if (av == AV_CSHIFT || av == AV_EOSHIFT) r = f77_av_shift(&A, av == AV_EOSHIFT);
    else if (av == AV_SHAPE || av == AV_LBOUND || av == AV_UBOUND) r = f77_av_bounds(av, &A);
    else if (av == AV_RESHAPE) r = f77_av_reshape(&A);
    else if (av == AV_SPREAD) r = f77_av_spread(&A);
    if (r != -2) return r;
badarg:
    f77_error("the arguments of this array-valued intrinsic are not ones it takes");
    return -1;
}

/* Replace the statement's text [b, e) by hidden array s's name: the
 * change in length (nothing changes, and it is said, if it would not fit). */
static int f77_text_replace(int b, int e, int s) {
    int len; int d;
    len = (int)strlen(f77_sname[s]);
    d = len - (e - b);
    if (lx_stmt_len + d >= F77_MAX_STMT) { f77_error("statement too long once its array temporaries are named"); return 0; }
    memmove(lx_stmt + b + len, lx_stmt + e, (size_t)(lx_stmt_len - e));
    memmove(lx_brk + b + len, lx_brk + e, (size_t)(lx_stmt_len - e));
    memcpy(lx_stmt + b, f77_sname[s], (size_t)len);
    memset(lx_brk + b, 0, (size_t)len);
    lx_stmt_len = lx_stmt_len + d;
    lx_stmt[lx_stmt_len] = 0;
    return d;
}

/* Evaluate the array-valued references and constructors in the text
 * [from, *to), innermost first, each replaced by its hidden array's name;
 * *to follows the text.  How many there were.  The caller re-scans. */
/* The component of type dt whose name is at text offset *i, past its
 * '%': its index, or -1 for a name the type has not; *i past the name. */
static int f77_text_comp(int dt, int *i) {
    char nm[F77_MAX_NAME];
    int k; int c;
    k = 0;
    while (*i < lx_stmt_len && (lx_isalpha(lx_stmt[*i]) || lx_isdigit(lx_stmt[*i]))) { if (k < F77_MAX_NAME - 1) nm[k++] = lx_stmt[*i]; *i = *i + 1; }
    nm[k] = 0;
    for (c = f77_dt_c0[dt]; c < f77_dt_c0[dt] + f77_dt_nc[dt]; c++) if (strcmp(f77_dc_name[c], nm) == 0) return c;
    return -1;
}
/* Is the designator whose base sy's name ends at text offset i an array
 * (its last component an array without subscripts, or a section of
 * one)?  Read from the text and the types, nothing compiled; *end past
 * it. */
static int f77_desig_text_array(int sy, int i, int *end) {
    int dt; int arr;
    arr = 0;
    if (i < lx_stmt_len && lx_stmt[i] == '(') { arr = f77_paren_has_colon_at(i); i = f77_match_paren(i); }
    else arr = f77_srank[sy] > 0;
    dt = f77_sdt[sy];
    while (i < lx_stmt_len && lx_stmt[i] == '%' && dt >= 0) {
        int c;
        i = i + 1;
        c = f77_text_comp(dt, &i);
        if (c < 0) { *end = i; return 0; }     /* said where it is parsed */
        if (i < lx_stmt_len && lx_stmt[i] == '(') {
            if (f77_dc_rank[c] > 0) arr = arr || f77_paren_has_colon_at(i);
            i = f77_match_paren(i);
        } else if (f77_dc_rank[c] > 0) arr = 1;
        dt = f77_dc_dt[c];
    }
    *end = i;
    return arr;
}

/* The array-valued designators in the text [from, *to) -- S%V, S%V(2:3),
 * A(I)%M(:,J) -- each a hidden array over its storage, through a
 * descriptor, its text replaced by the hidden array's name; *to follows
 * the text.  A scalar one is left where it is, to be compiled where it
 * is parsed (it may sit behind a condition). */
static int f77_desig_hoist(int from, int *to) {
    int i; int n; int nerr0;
    n = 0;
    nerr0 = f77_nerr;
    i = from;
    while (i < *to) {
        if (lx_stmt[i] == '\'') {
            i = i + 1;
            while (i < *to && lx_stmt[i] != '\'') i = i + 1;
            i = i + 1;
            continue;
        }
        if (lx_stmt[i] == '(') {
            int c;
            c = f77_ido_ctl(i);
            if (c >= 0 && c <= *to) { i = c; continue; }
        }
        if (lx_isalpha(lx_stmt[i]) && f77_name_starts(i, from)) {
            char nm[F77_MAX_NAME];
            int b; int k; int sy; int e;
            b = i;
            k = 0;
            while (i < *to && (lx_isalpha(lx_stmt[i]) || lx_isdigit(lx_stmt[i]))) { if (k < F77_MAX_NAME - 1) nm[k++] = lx_stmt[i]; i = i + 1; }
            nm[k] = 0;
            sy = f77_sym_find(nm);
            if (sy < 0 || f77_sty[sy] != TY_DERIVED) continue;
            e = i;
            if (e < *to && lx_stmt[e] == '(') e = f77_match_paren(e);
            if (!(e < *to && lx_stmt[e] == '%')) continue;
            if (!f77_desig_text_array(sy, i, &e)) { i = e; continue; }     /* a scalar: where it is */
            if ((b >= 11 && strncmp(lx_stmt + b - 11, "ASSOCIATED(", 11) == 0) ||
                (b >= 10 && strncmp(lx_stmt + b - 10, "ALLOCATED(", 10) == 0)) { i = e; continue; }   /* the pointer itself */
            {
                int t; int end; int aa; int nt; int saved; int h; int q;
                int ext[F77_MAX_RANK];
                f77_scan_from(b);
                f77_tok();
                if (f77_sptr[sy] && f77_srank[sy] == 0) sy = f77_ptr_deref(sy);     /* a POINTER's target */
                t = f77_dt_desig(sy);
                if (f77_nerr > nerr0) return n;
                end = lx_t == T_EOF ? lx_stmt_len : (int)(lx_rts - lx_stmt);
                if (f77_srank[t] == 0) { f77_error("an array-valued designator the compiler could not place"); return n; }
                if (f77_shidden[t]) {
                    /* over an array of structures: a hidden array already */
                    k = lx_stmt_len;
                    f77_text_replace(b, end, t);
                    *to = *to + (lx_stmt_len - k);
                    i = b + (int)strlen(f77_sname[t]);
                    n = n + 1;
                    continue;
                }
                if (f77_sptr[t] && f77_sashape[t] && lx_t != T_LP) {
                    /* a whole pointer component: its own descriptor, its
                     * bounds with it (LBOUND of it is its lower bound) */
                    h = f77_hidden_array(f77_sty[t], f77_slog[t], f77_snar[t], f77_srank[t], f77_sval[t]);
                    f77_sptr[h] = 1;
                    f77_char_like(h, t);
                    f77_sdt[h] = f77_sdt[t];
                    k = lx_stmt_len;
                    f77_text_replace(b, end, h);
                    *to = *to + (lx_stmt_len - k);
                    i = b + (int)strlen(f77_sname[h]);
                    n = n + 1;
                    continue;
                }
                saved = f77_naa;
                if (lx_t == T_LP) {
                    f77_tok();
                    f77_aa_section(t);
                    aa = f77_act_aa;
                    if (aa < 0) { f77_naa = saved; return n; }
                    if (f77_aa_soff[aa] >= 0) { f77_error("substrings of a component's section are not supported yet"); f77_naa = saved; return n; }
                    end = lx_t == T_EOF ? lx_stmt_len : (int)(lx_rts - lx_stmt);
                } else aa = f77_aa_new(t);
                if (aa < 0) return n;
                nt = 0;
                for (q = 0; q < f77_srank[t]; q++)
                    if (!f77_aa_sec[aa] || f77_aa_trip[aa][q]) {
                        int lo; int hi;
                        if (f77_aa_sec[aa]) ext[nt++] = f77_aa_ext[aa][q];
                        else if (f77_sashape[t]) {            /* a pointer component's: its descriptor's */
                            f77_dim_bounds(t, q, &lo, &hi);
                            ext[nt++] = f77_extent(lo, hi, f77_iconst(1));
                        } else ext[nt++] = f77_iconst(f77_sext[t][q]);
                    }
                h = f77_hidden_array(f77_sty[t], f77_slog[t], f77_snar[t], nt, f77_aa_desc(aa, nt));
                f77_naa = saved;
                f77_char_like(h, t);
                f77_sdt[h] = f77_sdt[t];
                f77_hid_note_ext(h, nt, ext);
                k = lx_stmt_len;
                f77_text_replace(b, end, h);
                *to = *to + (lx_stmt_len - k);
                i = b + (int)strlen(f77_sname[h]);
                n = n + 1;
            }
            continue;
        }
        i = i + 1;
    }
    return n;
}

/* A vector subscript that is an expression -- A(2*IV), A(IV + 1), or a
 * PARAMETER array's name -- is evaluated into a hidden INTEGER array, and
 * the subscript is then that array's name, the vector subscript f77
 * knows.  Text [from, *to), as f77_hoist; the number made.  (It was
 * refused as "a whole array in an expression", and in an ELEMENTAL
 * SUBROUTINE's actual it compiled, to the wrong elements.) */
static int f77_vecsub_hoist(int from, int *to) {
    int n; int i; int nerr0;
    n = 0;
    nerr0 = f77_nerr;
    i = from;
    while (i < *to) {
        if (lx_stmt[i] == '\'') {
            i = i + 1;
            while (i < lx_stmt_len && lx_stmt[i] != '\'') i = i + 1;
            i = i + 1;
            continue;
        }
        if (lx_isalpha(lx_stmt[i]) && f77_name_starts(i, from)) {
            char nm[F77_MAX_NAME];
            int k; int sy; int a; int close; int depth; int j; int made;
            k = 0;
            while (i < lx_stmt_len && (lx_isalpha(lx_stmt[i]) || lx_isdigit(lx_stmt[i]) || lx_stmt[i] == '_')) {
                if (k < F77_MAX_NAME - 1) nm[k++] = lx_stmt[i];
                i = i + 1;
            }
            nm[k] = 0;
            sy = f77_sym_find(nm);
            if (sy < 0 || f77_srank[sy] == 0 || i >= *to || lx_stmt[i] != '(') continue;
            close = f77_match_paren(i) - 1;
            if (close > *to) continue;
            /* each subscript [a, j): one with no ':' of its own, over an
             * array, that is not already a vector subscript */
            made = 0;
            a = i + 1; depth = 0;
            for (j = a; j <= close && !made; j++) {
                int c; int colon; int q; int at; int h; int len0;
                c = lx_stmt[j];
                if (c == '\'') { j = j + 1; while (j < close && lx_stmt[j] != '\'') j = j + 1; continue; }
                if (c == '(') { depth = depth + 1; continue; }
                if (c == ')' && j < close) { depth = depth - 1; continue; }
                if (!(j == close || (c == ',' && depth == 0))) continue;
                colon = 0;
                { int d2; d2 = 0;
                  for (q = a; q < j; q++) {
                      if (lx_stmt[q] == '(') d2++; else if (lx_stmt[q] == ')') d2--;
                      else if (lx_stmt[q] == ':' && d2 == 0) colon = 1;
                  } }
                if (!colon && j > a && !f77_text_is_vecsub(a) && f77_aex_first(a, j, &at) >= 0) {
                    len0 = lx_stmt_len;
                    h = f77_av_operand(a, j);
                    if (h < 0 || f77_nerr > nerr0) return n;
                    f77_text_replace(a, j, h);
                    *to = *to + (lx_stmt_len - len0);
                    n = n + 1;
                    made = 1;
                }
                a = j + 1;
            }
            if (made) i = from;         /* the text moved: look again from the start */
            continue;
        }
        i = i + 1;
    }
    return n;
}

static int f77_hoist(int from, int *to) {
    int n; int nerr0;
    n = 0;
    nerr0 = f77_nerr;
    n = f77_desig_hoist(from, to);
    if (f77_nerr > nerr0) return n;
    n = n + f77_vecsub_hoist(from, to);
    if (f77_nerr > nerr0) return n;
    return n + f77_av_hoist(from, to, 0);
}

/* The array-valued references and constructors of the text [from, *to),
 * leftmost innermost first, each evaluated into a hidden array whose
 * name replaces it; with acon, the constructors only.  The number made. */
static int f77_av_hoist(int from, int *to, int acon) {
    int n; int nerr0;
    n = 0;
    nerr0 = f77_nerr;
    for (;;) {
        int av; int b; int close; int s; int len0;
        av = f77_av_find(from, *to, &b, &close);
        if (av == AV_NONE || (acon && av != AV_ACON)) break;
        len0 = lx_stmt_len;
        s = f77_av_eval(av, b, close);
        if (s < 0 || f77_nerr > nerr0) break;
        close = close + (lx_stmt_len - len0);        /* a constructor's implied DO hoists in place */
        f77_text_replace(b, close, s);
        if (f77_nerr > nerr0) break;
        *to = *to + (lx_stmt_len - len0);
        n = n + 1;
    }
    return n;
}

/* A call's actuals, lx_t at their '(': array-valued intrinsics and
 * constructors among them evaluated first (f77_hoist) -- the temporaries
 * go on the f77_tfree list the call frees after it -- and lx_t at the '('
 * again.  An actual that is an array expression other than an array or a
 * section is evaluated into a hidden array as well. */
static int f77_text_is_char_operand(int sy, int from, int to);
static void f77_hoist_actuals(void) {
    int open; int end; int changed; int nerr0;
    if (lx_t != T_LP) return;
    open = (int)(lx_rts - lx_stmt);
    end = f77_match_paren(open) - 1;
    nerr0 = f77_nerr;
    changed = f77_hoist(open + 1, &end);
    /* an actual that is an array expression other than an array or a
     * section (CALL S(A+1.0)) is evaluated into a hidden array, passed as
     * one */
    for (;;) {
        F77Args A;
        int k; int found;
        if (f77_nerr > nerr0 || !f77_args_at(open, &A)) break;
        found = 0;
        for (k = 0; k < A.n; k++) {
            int sy; int at; int h;
            sy = f77_aex_first(A.from[k], A.to[k], &at);
            if (sy < 0) continue;
            if (at == A.from[k] && (f77_sty[sy] == TY_CHAR ? f77_text_is_char_operand(sy, A.from[k], A.to[k])
                                                           : f77_text_is_operand(sy, A.from[k], A.to[k])) &&
                !f77_paren_has_vecsub_at(at + (int)strlen(f77_sname[sy]))) continue;   /* a vector subscript's: a copy */
            h = f77_av_operand(A.from[k], A.to[k]);
            if (h < 0) break;
            f77_text_replace(A.from[k], A.to[k], h);
            found = 1;
            changed = 1;
            break;
        }
        if (!found) break;
    }
    if (changed) f77_scan_from(open);
}

/* An actual that is an expression: its value in a temporary, whose
 * address is passed. */
static int f77_actual_value(void) {
    int v; int vty; int vhi; int tmp; int alias;
    /* TRIM(S) and (S) are S's own characters, where they are */
    alias = lx_t == T_LP || (lx_t == T_NAME && strcmp(lex_name, "TRIM") == 0);
    v = f77_expr();
    vty = ex_ty;
    vhi = ex_hi;
    f77_act_ty = f77_gty(vty, ex_log);
    f77_act_dt = vty == TY_DERIVED ? ex_dt : -1;
    if (vty == TY_CHAR) {
        /* A character value is already an address.  One that is a
         * variable's own storage is copied: the actual is the value the
         * expression had, and the callee may store into the variable
         * (CALL SUB(TRIM(STR), STR) blanked STR and then read it). */
        f77_act_len = ex_len;
        if (alias) {
            int args[4];
            args[0] = v; args[1] = ex_len; args[2] = v; args[3] = f77_iconst(0);
            v = f77_call_i("f77_cat", 4, args);
        }
        return v;
    }
    f77_act_len = -1;
    if (vty == TY_DERIVED) return f77_dcx_arg(alias ? f77_dt_own_value(v, ex_dt) : v);   /* a structure's value is its address (a constructor's temporary) */
    f77_frame = f77_frame + f77_tysize(vty);
    tmp = hi_emit(HI_ALLOCA, f77_aty(vty), -1, -1, 0 - f77_frame, NULL);
    f77_alloca_add(tmp, 0 - f77_frame);
    f77_store_at(tmp, vty, v, vty, vhi);
    return tmp;
}

static int f77_actual_addr(void) {
    int s;
    int named;
    int v;

    f77_act_ty = -1;
    f77_act_dt = -1;
    f77_act_aa = -1;
    f77_act_pslot = -1;

    if (lx_t == T_NAME && strcmp(lex_name, "TRANSFER") == 0 && lx_rp < lx_rpe && *lx_rp == '(' &&
        f77_find_unit(lex_name) < 0) {
        int ts;
        ts = f77_sym_find(lex_name);
        if (ts < 0 || !(f77_sarg[ts] || f77_sexternal[ts] || f77_srank[ts] > 0)) return f77_transfer_actual();
    }

    if (lx_t == T_NAME && f77_actual_is_simple()) {
        /* A bare name that is a procedure -- EXTERNAL, a unit of this
         * file, or INTRINSIC -- passes the procedure's address.  A name
         * the unit has typed, stored, shaped or received as a dummy is
         * its variable; so is a bare intrinsic name no INTRINSIC
         * statement covers (F77 8.8, 15.10): CALL SETOUT(IFIX) passes
         * the implicitly typed variable IFIX, which the callee may store
         * through.  Found by fort370 in NPSOL's LSADDS. */
        int after;
        int sf;
        after = (int)(lx_rte - lx_stmt);
        if (after >= lx_stmt_len || lx_stmt[after] != '(') {
            sf = f77_sym_find(lex_name);
            if (sf < 0 || (!f77_sstored[sf] && f77_srank[sf] == 0 &&
                           !f77_sarg[sf] && !f77_scom[sf] && !f77_sparam[sf])) {
                if ((sf >= 0 && f77_sexternal[sf]) || f77_find_unit(lex_name) >= 0) {
                    char *pn;
                    int pu;
                    /* by the name it links by: a USEd or hosted procedure's */
                    pu = f77_find_unit(lex_name);
                    if (sf >= 0 && f77_slink[sf]) pn = f77_slink[sf];
                    else if (pu >= 0) pn = f77_ulink[pu];
                    else pn = strdup(lex_name);
                    if (sf >= 0 && f77_sme[sf] >= 0 && f77_me_kind[f77_sme[sf]] == F77_ME_GENERIC) {
                        f77_error("a generic name cannot be an actual argument");
                    }
                    f77_tok();
                    f77_act_len = -1;
                    return hi_emit(HI_FADDR, HL_ADDR_TY, -1, -1, 0, pn);
                }
                if (sf >= 0 && f77_sintrinsic[sf]) {
                    char *rn;
                    rn = f77_intrinsic_proc(lex_name);
                    f77_tok();
                    f77_act_len = -1;
                    if (rn == NULL) { f77_error("this intrinsic cannot be passed as an argument"); return f77_iconst(0); }
                    return hi_emit(HI_FADDR, HL_ADDR_TY, -1, -1, 0, rn);
                }
            }
        }
    }

    if (lx_t == T_NAME && (f77_find_func(lex_name) < 0 || f77_assoc_var(lex_name)) && f77_actual_is_simple() &&
        !f77_actual_is_call(lex_name)) {
        /* A bare name, or a subscripted element, is passed by address;
         * a whole array passes its base.  A FUNCTION reference is not a
         * variable, so it falls through and is evaluated below.
         *
         * f77_actual_is_simple() is what keeps `N-K+1` out of this
         * path: without it the leading NAME would be taken as the whole
         * actual, N's address passed, and `-K+1` left unconsumed. */
        s = f77_sym(lex_name);
        /* A PARAMETER is a named constant, not a variable.  Passing
         * its leftover alloca would hand the callee garbage; fall
         * through and evaluate into a temp, like N+0 already does. */
        named = 0;
        if ((f77_sty[s] == TY_DERIVED || f77_sptr[s]) && !f77_sparam[s]) {
            /* a structure, an element of one, or a designator: by address
             * as any variable (the scanner past the name now); a POINTER:
             * its target, and its slot for a POINTER dummy */
            f77_tok();
            named = 1;
            if (f77_sptr[s] && f77_srank[s] == 0 && f77_sty[s] == TY_DERIVED && f77_desig_follows()) s = f77_ptr_deref(s);
            if (f77_sty[s] == TY_DERIVED && f77_desig_follows()) s = f77_dt_desig(s);
            if (f77_sptr[s]) {
                if (lx_t == T_COMMA || lx_t == T_RP) { f77_act_pslot = f77_ptr_slot(s); f77_sstored[s] = 1; }
                if (f77_srank[s] == 0) s = f77_ptr_deref(s);
            }
        }

        if (f77_sty[s] == TY_CHAR) {
            if (!named) f77_tok();
            if (lx_t == T_LP && f77_srank[s] > 0 && f77_paren_has_colon()) {
                /* a section, as the other types' (a substring of each
                 * element may follow): the hidden length its elements' */
                f77_tok();
                v = f77_aa_section(s);
                if (f77_act_aa >= 0) f77_act_len = f77_aa_esz[f77_act_aa];
                else f77_act_len = f77_iconst(1);
                f77_act_ty = TY_CHAR + 16 + 4096 * f77_nsec_rank;
                return v;
            }
            if (lx_t != T_LP && f77_srank[s] > 0) {
                /* a whole array: recorded, f77_actuals_final decides */
                int clen;
                f77_act_aa = f77_aa_new(s);
                f77_act_len = f77_char_lenv(s, &clen);
                f77_act_ty = TY_CHAR + 16 + 4096 * f77_srank[s];
                if (f77_salloc[s]) return f77_desc_base(s);
                return f77_sval[s];
            }
            f77_char_whole_ok = 1;
            v = f77_char_ref(s);
            f77_char_whole_ok = 0;
            f77_act_len = ex_len;
            f77_act_ty = TY_CHAR;
            if (f77_srank[s] == 0) f77_sstored[s] = 1;
            return v;
        }
        f77_act_len = -1;
        if (!f77_sparam[s]) {
            if (!named) f77_tok();
            if (lx_t == T_LP && f77_srank[s] > 0 && f77_paren_has_colon()) {
                f77_tok();
                v = f77_aa_section(s);
                f77_act_ty = f77_sym_gty(s) + 16 + 4096 * f77_nsec_rank;
                f77_act_dt = f77_sty[s] == TY_DERIVED ? f77_sdt[s] : -1;
                return v;
            }
            f77_act_dt = f77_sty[s] == TY_DERIVED ? f77_sdt[s] : -1;
            if (lx_t == T_LP && f77_srank[s] > 0) {
                f77_tok();
                f77_act_ty = f77_sym_gty(s);
                return f77_subscript_addr(s);
            }
            f77_act_ty = f77_sym_gty(s) + (f77_srank[s] > 0 ? 16 : 0) + 4096 * f77_srank[s];
            if (f77_srank[s] > 0) f77_act_aa = f77_aa_new(s);
            if (f77_sashape[s]) return f77_sval[s];   /* f77_actuals_final decides */
            if (f77_salloc[s]) {            /* an ALLOCATABLE: its storage */
                f77_sstored[s] = 1;
                return f77_desc_base(s);
            }
            /* Taking the address of a split double escapes BOTH halves.
             * The promoter sees the lo alloca in h_carg and rejects it, but
             * the hi alloca appears nowhere -- it would stay promoted while
             * the callee read stale memory at offset+4.  A dead ADDI on the
             * hi slot is an address-taking use, which the promotion scan
             * rejects; DCE removes it afterwards, so it costs nothing in
             * the emitted code. */
            if (f77_srank[s] == 0) f77_sstored[s] = 1;   /* address escapes */
            if (f77_shi[s] >= 0)
                hi_emit(HI_ADDI, HL_ADDR_TY, f77_shi[s], -1, 0, NULL);
            return f77_sval[s];
        }
    }

    return f77_actual_value();
}

/* Is a CALL of nm the intrinsic MVBITS's?  Not when a unit of the file,
 * EXTERNAL or a dummy procedure makes the name the program's. */
static int f77_is_mvbits(char *nm) {
    int ds;
    if (strcmp(nm, "MVBITS") != 0 || f77_find_unit(nm) >= 0) return 0;
    ds = f77_sym_find(nm);
    return !(ds >= 0 && (f77_sexternal[ds] || (f77_sarg[ds] && f77_srank[ds] == 0)));
}

/* An ELEMENTAL procedure referenced with an array among its actuals, the
 * current token the '(' of them?  The reference is then made inside the
 * loops of the array expression it is part of, once for each element. */
static int f77_elem_ref(char *nm, int subr) {
    int open; int at;
    if (lx_t != T_LP || !(f77_elemental_name(nm) || (subr && f77_is_mvbits(nm)))) return 0;
    open = (int)(lx_rts - lx_stmt);
    if (f77_aex_first(open + 1, f77_match_paren(open) - 1, &at) < 0) return 0;
    if (f77_aex_k == 0) f77_error("an ELEMENTAL procedure's array argument is not supported here");
    return f77_aex_k > 0;
}

/* The text offset the actual starting at offset i ends at: its ',' or
 * the ')' of the list. */
static int f77_actual_end(int i) {
    while (i < lx_stmt_len && lx_stmt[i] != ',' && lx_stmt[i] != ')') {
        if (lx_stmt[i] == '\'') {
            i = i + 1;
            while (i < lx_stmt_len && lx_stmt[i] != '\'') i = i + 1;
            i = i + 1;
        } else if (lx_stmt[i] == '(') i = f77_match_paren(i);
        else i = i + 1;
    }
    return i;
}

/* An actual argument's address, f77_actual_addr's; in an elemental
 * reference (el: f77_elem_ref said so) an array among the actuals stands
 * for its current element.  An array or a section is that element where
 * it is, so that the procedure may define it; an expression over arrays
 * is the value of its current element. */
static int f77_actual(int el) {
    int from; int to; int s; int at; int v; int clen;
    if (!el) return f77_actual_addr();
    from = (int)(lx_rts - lx_stmt);
    to = f77_actual_end(from);
    s = f77_aex_first(from, to, &at);
    if (s < 0) return f77_actual_addr();
    f77_act_ty = -1; f77_act_dt = -1; f77_act_aa = -1; f77_act_pslot = -1;
    if (at != from || !f77_text_is_operand(s, from, to)) return f77_actual_value();
    f77_tok();
    v = f77_aex_elem_addr(s, lx_t != T_LP);
    f77_act_ty = f77_sym_gty(s);
    f77_act_dt = f77_sty[s] == TY_DERIVED ? f77_sdt[s] : -1;
    f77_act_len = f77_sty[s] == TY_CHAR ? f77_char_lenv(s, &clen) : -1;
    return v < 0 ? f77_iconst(0) : v;
}

/* --- inlining (ON by default since the allocator rework) --------------
 *
 * f77 is one-pass with no AST, so a callee's body is not sitting in a
 * data structure waiting to be spliced.  What IS available is its
 * source offset (phase 1 recorded it), so inlining here means
 * RE-LEXING the callee's body at the call site with its dummy
 * arguments bound to the actuals.
 *
 * Fortran makes the binding unusually clean: arguments are by
 * reference, so a dummy's "value" is just an address.  Inlining
 * therefore binds each dummy symbol to the actual's address value
 * directly -- no PARAM, no marshalling, no call.  That is the entire
 * saving, and on LINPACK it is DAXPY vanishing into DGEFA's inner loop.
 *
 * Everything the callee touches must be scoped: symbols and labels get
 * fresh bases, the control stack is checkpointed (f77_ctl_base -- a
 * callee label must not close a CALLER's DO loop), the caller's
 * assembled statement is saved, and so is the token scanner's own state,
 * or a nested splice resumes the outer call mid-nowhere.
 *
 * HISTORY: this shipped OFF for most of the compiler's life, measured
 * 2.30x-off / 2.79x-at-12 / 6.09x-at-40 vs clang on LINPACK, and a
 * long note here blamed the by-reference convention (a dummy stays an
 * address when spliced, so the splice "only buys call/return").  That
 * explanation is RETRACTED: the loss was the register allocator, not
 * the convention -- linear-interval liveness invented interference
 * between loops laid end to end, coloring failures landed on the
 * hottest nodes, and pair pins leaked across allocation rounds.  With
 * per-block liveness and iterated spilling (see hir_regalloc.h) the
 * same splice at the same threshold 12 measures LINPACK at 1.048x
 * clang against 1.123x with inlining off.  h_ld_ro (F77 15.9.3.6)
 * already hoists the loads the old note said needed scalar
 * replacement.
 *
 * F77_INLINE_MAX=<n> overrides the threshold; 0 disables.
 */

/* Is `u` worth and safe to inline here?  Recursion is excluded by
 * checking the active inline stack, which also covers mutual
 * recursion. */
static int f77_inline_disabled = -1;   /* -1 = not yet probed */
static int f77_inline_max;

static int f77_can_inline(int u) {
    int i;
    if (f77_inline_disabled < 0) {
        char *e;
        f77_inline_disabled = getenv("F77_NO_INLINE") ? 1 : 0;
        e = getenv("F77_INLINE_MAX");
        f77_inline_max = e ? atoi(e) : F77_INLINE_MAX_STMTS;
    }
    if (f77_inline_disabled) return 0;
    if (u < 0) return 0;
    if (f77_ukind[u] == F77_UNIT_PROGRAM) return 0;
    if (f77_urty[u] == TY_CHAR) return 0;
    if (f77_urty[u] == TY_DCPLX || f77_urty[u] == TY_DERIVED) return 0;     /* its result is the caller's temporary */
    if (f77_inline_depth >= F77_MAX_INLINE_DEPTH) return 0;
    if (f77_ustmts[u] > f77_inline_max) return 0;
    if (f77_unosplice[u]) return 0;
    if (u == f77_cur_unit) return 0;
    i = 0;
    while (i < f77_inline_depth) {
        if (f77_inline_unit[i] == u) return 0;
        i = i + 1;
    }
    return 1;
}

/* Bind one dummy argument to an actual's address, as a symbol whose
 * "storage" IS that address.  This is what a by-reference call would
 * have achieved via a PARAM, minus the call. */
static int f77_bind_actual(char *nm, int addr) {
    int s;
    if (f77_nsym >= F77_MAX_SYM) { f77_error("too many symbols"); return 0; }
    s = f77_nsym;
    strcpy(f77_sname[s], nm);
    f77_sty[s] = f77_implicit_ty(nm);
    f77_srank[s] = 0;
    f77_sarg[s] = 1;
    f77_shi[s] = -1;                 /* by-reference: value is an address */
    /* And the rest as f77_sym_param has them: they were left as whatever
     * symbol last had this index, often one of an earlier unit's -- a
     * spliced dummy at a PARAMETER's old index could not be assigned. */
    f77_scom[s] = 0;
    f77_ssaved[s] = 0;
    f77_sgidx[s] = -1;
    f77_sgoff[s] = 0;
    f77_sparam[s] = 0;
    f77_styped[s] = 0;
    f77_slen[s] = 1;
    f77_slenv[s] = -1;
    f77_spstr[s] = -1;
    f77_sexternal[s] = 0;
    f77_sauto[s] = 0;
    f77_slenx[s] = 0;
    f77_slink[s] = NULL;
    f77_sme[s] = -1;
    f77_sassoc[s] = 0;
    f77_sopt[s] = 0;
    f77_sptr[s] = 0;
    f77_starg[s] = 0;
    f77_scalc[s] = 0; f77_sintout[s] = 0; f77_sdeclared[s] = 0; f77_sparr[s] = 0;
    f77_shost[s] = 0;
    f77_sdt[s] = -1;
    f77_salloc[s] = 0;
    f77_sashape[s] = 0;
    f77_shidden[s] = 0;
    f77_sintrinsic[s] = 0;
    f77_slog[s] = 0;
    f77_snar[s] = 0;
    if (f77_imp_ready && nm[0] >= 'A' && nm[0] <= 'Z') {
        if (f77_sty[s] == TY_CHAR) f77_slen[s] = f77_imp_len[nm[0] - 'A'];
        f77_slog[s] = f77_imp_log[nm[0] - 'A'];
        f77_snar[s] = f77_imp_nar[nm[0] - 'A'];
    }
    /* And taken as stored.  A dummy's loads are asserted loop-invariant
     * (f77_ldro_note) because nothing else may change it while its own
     * unit runs; inlined, the callee runs as part of the caller, whose
     * loop may be changing the actual -- the DO variable in
     * DO 10 K = ... CALL RAMP(K, V), where RAMP's V = FLOAT(3*K+1) was
     * hoisted out of the loop and every V was the first trip's. */
    f77_sstored[s] = 1;
    { int d; d = 0; while (d < F77_MAX_RANK) { f77_sextsym[s][d] = -1; f77_slov[s][d] = -1; d = d + 1; } }
    f77_sval[s] = addr;
    f77_nsym = f77_nsym + 1;
    return s;
}

static void f77_statement(void);

/* Splice unit `u`'s body in at the current point, with `addrs[0..n)`
 * bound to its dummy arguments.  Returns the FUNCTION result symbol,
 * or -1 for a SUBROUTINE. */
static int f77_inline_unit_body(int u, int *addrs, int nargs) {
    F77LxSave sv;                    /* the callee's statements move the cursor */
    int save_label;
    int save_line;
    int save_stmt_line;
    int save_pos;
    int save_scope;
    int save_lblbase;
    int save_nlabel;
    int save_ctl;
    int save_ctl_base;
    int save_unit;
    int save_ret;
    int save_result;
    int save_stf_n;
    int save_stf_pool;
    int save_imp_map[26];            /* the caller's IMPLICIT, which the */
    int save_imp_len[26];            /* callee does not share */
    int save_imp_log[26];
    int save_imp_nar[26];
    int save_imp_ready;
    int save_imp_none;
    int save_imp_said;
    int b_cont;
    int skip;
    int i;
    int rty;
    int result;

    /* Checkpoint everything the callee will disturb. */
    f77_lx_save(&sv);
    save_label = lx_stmt_label;
    save_line = lx_line;
    save_stmt_line = lx_stmt_line;
    save_pos = lx_pos;
    save_scope = f77_scope_base;
    save_lblbase = f77_label_base;
    save_nlabel = f77_nlabel;
    save_ctl = ctl_n;
    save_ctl_base = f77_ctl_base;
    save_unit = f77_cur_unit;
    save_ret = f77_inline_ret_blk;
    save_result = f77_inline_result;
    save_stf_n = f77_stf_n;
    save_stf_pool = f77_stf_pool_n;

    /* The callee is typed by its own rules: a unit with an IMPLICIT is
     * never spliced (f77_unosplice), so its rule is the default one,
     * whatever the caller's IMPLICIT or IMPLICIT NONE says.  Under the
     * caller's, IMPLICIT INTEGER (A-Z) made the callee's Y = 2.5 store
     * 2, and IMPLICIT NONE refused its undeclared names.  From fort370. */
    memcpy(save_imp_map, f77_imp_map, sizeof save_imp_map);
    memcpy(save_imp_len, f77_imp_len, sizeof save_imp_len);
    memcpy(save_imp_log, f77_imp_log, sizeof save_imp_log);
    memcpy(save_imp_nar, f77_imp_nar, sizeof save_imp_nar);
    save_imp_ready = f77_imp_ready;
    save_imp_none = f77_imp_none;
    save_imp_said = f77_imp_said;
    for (i = 0; i < 26; i++) {
        f77_imp_map[i] = (i >= 'I' - 'A' && i <= 'N' - 'A') ? TY_INT : TY_FLOAT;
        f77_imp_len[i] = 1;
        f77_imp_log[i] = 0;
        f77_imp_nar[i] = 0;
    }
    f77_imp_ready = 1;
    f77_imp_none = 0;
    f77_imp_said = 0;

    b_cont = hir_new_block();

    f77_scope_base = f77_nsym;
    f77_label_base = f77_nlabel;
    f77_ctl_base = ctl_n;
    f77_inline_ret_blk = b_cont;
    f77_cur_unit = u;
    f77_inline_unit[f77_inline_depth] = u;
    f77_inline_depth = f77_inline_depth + 1;
    f77_inline_count = f77_inline_count + 1;

    /* Read the callee's header and bind its dummies to the actuals. */
    lx_pos = f77_upos[u];
    lx_line = f77_uline[u];
    if (!f77_next_stmt()) { f77_error("inline: empty unit"); }
    if (f77_ukind[u] == F77_UNIT_SUBR) skip = 10;
    else skip = f77_function_skip();
    f77_scan_from(skip);
    if (lx_t == T_NAME) f77_tok();
    f77_hdr_skip_len();
    i = 0;
    if (lx_t == T_LP) {
        f77_tok();
        while (lx_t == T_NAME) {
            if (i < nargs) f77_bind_actual(lex_name, addrs[i]);
            else           f77_sym(lex_name);   /* missing actual: local */
            i = i + 1;
            f77_tok();
            if (lx_t != T_COMMA) break;
            f77_tok();
        }
        if (lx_t == T_RP) f77_tok();
    }

    result = -1;
    if (f77_ukind[u] == F77_UNIT_FUNC) {
        rty = f77_urty[u];
        result = f77_sym(f77_uname[u]);
        f77_sty[result] = rty;
        f77_snar[result] = f77_urnar[u];
        f77_sarg[result] = 0;
        f77_realloc_sym(result);
    }
    f77_inline_result = result;

    /* Body. */
    for (;;) {
        if (!f77_next_stmt()) break;
        if (f77_is_unit_end()) break;
        if (f77_unit_header_ty() >= 0 || f77_starts("SUBROUTINE")) break;
        f77_statement();
    }

    f77_goto_blk(b_cont);
    f77_begin_blk(b_cont);

    /* Restore.  The callee's statement functions go with it: a caller
     * variable of the same name must not resolve to them. */
    f77_stf_n = save_stf_n;
    f77_stf_pool_n = save_stf_pool;
    memcpy(f77_imp_map, save_imp_map, sizeof save_imp_map);
    memcpy(f77_imp_len, save_imp_len, sizeof save_imp_len);
    memcpy(f77_imp_log, save_imp_log, sizeof save_imp_log);
    memcpy(f77_imp_nar, save_imp_nar, sizeof save_imp_nar);
    f77_imp_ready = save_imp_ready;
    f77_imp_none = save_imp_none;
    f77_imp_said = save_imp_said;
    f77_inline_depth = f77_inline_depth - 1;
    f77_cur_unit = save_unit;
    f77_inline_ret_blk = save_ret;
    f77_inline_result = save_result;
    /* f77_nsym is deliberately NOT restored: the FUNCTION result
     * symbol must outlive the splice so the caller can load it.  The
     * callee's names end here, though: left as they were, the caller's
     * first use of a name after the call found the callee's variable of
     * that name -- its type, its rank, a dummy's actual -- where it
     * should have made its own (X = 2.5 stored 2 after a call of a
     * FUNCTION with an INTEGER X). */
    for (i = f77_scope_base; i < f77_nsym; i++) f77_sname[i][0] = '%';
    f77_scope_base = save_scope;
    f77_label_base = save_lblbase;
    f77_nlabel = save_nlabel;
    ctl_n = save_ctl;
    f77_ctl_base = save_ctl_base;
    lx_pos = save_pos;
    lx_line = save_line;
    lx_stmt_line = save_stmt_line;   /* or the caller's next diagnostic names the callee's last line */
    f77_lx_restore(&sv);
    lx_stmt_label = save_label;

    return result;
}

/* CALL name(a1, a2, ...) */
static int f77_call_mk;

/* The intrinsic subroutines of Fortran 90 13.13 that live in the
 * runtime: DATE_AND_TIME, SYSTEM_CLOCK, RANDOM_NUMBER, RANDOM_SEED --
 * unless the program has a procedure of the name.  Their arguments by
 * position or keyword, each optional but RANDOM_NUMBER's; an array one
 * by descriptor.  1 when nm was one of them. */
static int f77_intr_sub(char *nm, int nargs, int *addrs, int *lens, int *tys, char kws[][F77_MAX_NAME], int *aas) {
    static char *dn[][5] = { { "DATE_AND_TIME", "DATE", "TIME", "ZONE", "VALUES" },
                             { "SYSTEM_CLOCK", "COUNT", "COUNT_RATE", "COUNT_MAX", 0 },
                             { "RANDOM_SEED", "SIZE", "PUT", "GET", 0 },
                             { "RANDOM_NUMBER", "HARVEST", 0, 0, 0 } };
    int w; int nd; int i; int got[4]; int ds;
    char m[F77_MAX_NAME + 80];
    for (w = 0; w < 4; w++) if (strcmp(nm, dn[w][0]) == 0) break;
    if (w == 4) return 0;
    ds = f77_sym_find(nm);
    if (f77_find_unit(nm) >= 0 || (ds >= 0 && (f77_sexternal[ds] || f77_slink[ds] || f77_sme[ds] >= 0 || f77_sarg[ds]))) return 0;
    for (nd = 0; nd < 4 && dn[w][nd + 1]; nd++) got[nd] = -1;
    for (i = 0; i < nargs && i < F77_MAX_ACTUALS; i++) {
        int j;
        if (kws[i][0]) { for (j = 0; j < nd; j++) if (strcmp(kws[i], dn[w][j + 1]) == 0) break; }
        else j = i;
        if (j >= nd || got[j] >= 0) { sprintf(m, "the arguments of %s are not ones it takes", nm); f77_error(m); return 1; }
        got[j] = i;
    }
    if (w == 3) {
        /* RANDOM_NUMBER(HARVEST): a REAL or DOUBLE PRECISION scalar or array */
        int t; int args[3];
        i = got[0];
        if (i < 0) { f77_error("RANDOM_NUMBER needs its HARVEST"); return 1; }
        t = tys[i] & 15;
        if (t != TY_FLOAT && t != TY_DOUBLE) { f77_error("RANDOM_NUMBER's HARVEST is REAL or DOUBLE PRECISION"); return 1; }
        if (aas[i] >= 0) {
            int r;
            r = (tys[i] >> 12) & 15;
            args[0] = f77_aa_desc(aas[i], r); args[1] = f77_iconst(r); args[2] = f77_iconst(t == TY_DOUBLE);
            f77_call_i("f77_random_desc", 3, args);
        } else {
            args[0] = addrs[i];
            f77_call_i(t == TY_DOUBLE ? "f77_random_d" : "f77_random_r", 1, args);
        }
        return 1;
    }
    {
        int args[7]; int k; int n;
        n = 0;
        for (k = 0; k < nd; k++) {
            int isarr; int ischar;
            i = got[k];
            isarr = (w == 0 && k == 3) || (w == 2 && k > 0);
            ischar = w == 0 && k < 3;
            if (i < 0) {
                args[n++] = f77_iconst(0);
                if (ischar) args[n++] = f77_iconst(0);
                continue;
            }
            if (ischar) {
                if ((tys[i] & 15) != TY_CHAR || aas[i] >= 0) { sprintf(m, "%s's %s is a CHARACTER scalar", nm, dn[w][k + 1]); f77_error(m); return 1; }
                args[n++] = addrs[i]; args[n++] = lens[i];
            } else if (isarr) {
                if ((tys[i] & 15) != TY_INT || aas[i] < 0 || ((tys[i] >> 12) & 15) != 1) { sprintf(m, "%s's %s is an INTEGER array of rank 1", nm, dn[w][k + 1]); f77_error(m); return 1; }
                args[n++] = f77_aa_desc(aas[i], 1);
            } else {
                if ((tys[i] & 15) != TY_INT || aas[i] >= 0) { sprintf(m, "%s's %s is an INTEGER scalar", nm, dn[w][k + 1]); f77_error(m); return 1; }
                args[n++] = addrs[i];
            }
        }
        f77_call_i(w == 0 ? "f77_date_and_time_d" : w == 1 ? "f77_system_clock" : "f77_random_seed_d", n, args);
    }
    return 1;
}

static void f77_stmt_call1(int skip) {
    char nm[F77_MAX_NAME];
    int addrs[F77_MAX_ACTUALS];
    int lens[F77_MAX_ACTUALS];
    int tys[F77_MAX_ACTUALS];
    int dts[F77_MAX_ACTUALS];
    char kws[F77_MAX_ACTUALS][F77_MAX_NAME];
            int pss[F77_MAX_ACTUALS];
    int aas[F77_MAX_ACTUALS];
    int aamk;
    int fe;
    char *cname;
    int alts[16];
    int nalt;
    int cb;
    int nargs;
    int nc;
    int r;
    int fptr;
    int el;

    f77_scan_from(skip);
    if (lx_t != T_NAME) { f77_error("CALL needs a subroutine name"); return; }
    strcpy(nm, lex_name);
    f77_tok();
    el = f77_elem_ref(nm, 1);
    if (!el) f77_hoist_actuals();

    nargs = 0;
    nalt = 0;
    aamk = f77_naa;
    if (lx_t == T_LP) {
        f77_tok();
        if (lx_t != T_RP) {
            for (;;) {
                if (lx_t == T_STAR) {
                    /* *label: an alternate return */
                    f77_tok();
                    if (lx_t != T_ICON) { f77_error("* needs a statement label"); return; }
                    if (nalt < 16) { alts[nalt] = lex_ival; nalt = nalt + 1; }
                    f77_tok();
                    if (lx_t != T_COMMA) break;
                    f77_tok();
                    continue;
                }
                /* Evaluated before any h_carg slot is reserved -- see
                 * the note in the FUNCTION path. */
                if (nargs < F77_MAX_ACTUALS) {
                    f77_kw_take(kws[nargs]);
                    addrs[nargs] = f77_actual(el); lens[nargs] = f77_act_len; tys[nargs] = f77_act_ty; aas[nargs] = f77_act_aa; pss[nargs] = f77_act_pslot;
                    dts[nargs] = f77_act_dt;
                }
                else f77_actual(el);
                nargs = nargs + 1;
                if (lx_t != T_COMMA) break;
                f77_tok();
            }
        }
        if (lx_t != T_RP) f77_error("expected ) after arguments");
        else f77_tok();
    }
    if (nalt == 0 && f77_intr_sub(nm, nargs, addrs, lens, tys, kws, aas)) { f77_naa = aamk; return; }
    {
        /* the callee, for its dummies: a unit of this file, else a module
         * procedure (a generic's specific), else an implicit interface */
        int fu; int ds;
        fu = -1; fe = -1;
        ds = f77_sym_find(nm);
        if (!(ds >= 0 && f77_sarg[ds] && f77_srank[ds] == 0)) {
            fu = f77_find_unit(nm);
            if (fu >= 0 && ds >= 0 && f77_sme[ds] >= 0 && f77_me_iface[f77_sme[ds]]) fu = -1;   /* by its interface body */
            if (fu < 0 && ds >= 0 && f77_sme[ds] >= 0) {
                fe = f77_sme[ds];
                if (f77_me_kind[fe] == F77_ME_GENERIC) { f77_gp_dts = dts; fe = f77_generic_pick_kw(fe, tys, kws, nargs > 64 ? 64 : nargs); f77_gp_dts = NULL; }
            }
        }
        if (!f77_actuals_order(fu, fe, nm, addrs, lens, tys, aas, kws, &nargs, pss)) return;
        f77_actuals_final(addrs, aas, nargs, fu, fe, pss);
        {
            int hx;
            hx = f77_host_extra(fu);
            if (hx >= 0 && nargs < F77_MAX_ACTUALS) { addrs[nargs] = hx; lens[nargs] = -1; tys[nargs] = -1; nargs = nargs + 1; }
        }
        f77_naa = aamk;
    }
    fptr = -1;
    {
        int ds;
        ds = f77_sym_find(nm);
        if (ds >= 0 && f77_sarg[ds] && f77_srank[ds] == 0) fptr = f77_sval[ds];   /* dummy procedure */
        /* MIL-STD-1753's MVBITS(M, I, LEN, N, J), in line unless a unit
         * of the file or EXTERNAL makes it the program's: LEN bits of M
         * from bit I into N from bit J.  The items are taken as
         * fullword INTEGERs. */
        /* Fortran 95's CPU_TIME(T): processor seconds, REAL or DOUBLE
         * PRECISION, unless the program has its own */
        if (strcmp(nm, "CPU_TIME") == 0 && fptr < 0 && nalt == 0 && f77_find_unit(nm) < 0 &&
            !(ds >= 0 && (f77_sexternal[ds] || f77_slink[ds]))) {
            int args[1];
            if (nargs != 1 || (tys[0] != TY_FLOAT && tys[0] != TY_DOUBLE)) {
                f77_error("CPU_TIME needs one REAL or DOUBLE PRECISION argument");
                return;
            }
            args[0] = addrs[0];
            f77_call_i(tys[0] == TY_FLOAT ? "f77_cpu_time_r" : "f77_cpu_time_d", 1, args);
            return;
        }
        if (nalt == 0 && f77_is_mvbits(nm)) {
            int v[5];
            int k;
            int m;
            if (nargs != 5) { f77_error("MVBITS needs five arguments"); return; }
            for (k = 0; k < 5; k++) v[k] = hi_emit(HI_LOAD, TY_INT, addrs[k], -1, 0, NULL);
            m = f77_bitmask(v[2]);
            k = hi_emit(HI_SRL, TY_INT, v[0], v[1], 0, NULL);
            k = hi_emit(HI_AND, TY_INT, k, m, 0, NULL);
            k = hi_emit(HI_SLL, TY_INT, k, v[4], 0, NULL);
            m = hi_emit(HI_SLL, TY_INT, m, v[4], 0, NULL);
            m = hi_emit(HI_BNOT, TY_INT, m, -1, 0, NULL);
            m = hi_emit(HI_AND, TY_INT, v[3], m, 0, NULL);
            m = hi_emit(HI_OR, TY_INT, m, k, 0, NULL);
            hi_emit(HI_STORE, TY_INT, addrs[3], m, 0, NULL);
            return;
        }
    }
    if (fptr < 0 && nalt == 0) {
        int u;
        u = f77_find_unit(nm);
        if (u >= 0 && u == f77_cur_unit && f77_inline_depth == 0 && !f77_urecur[u]) {
            char m[F77_MAX_NAME + 60];
            sprintf(m, "%s is not RECURSIVE: it cannot call itself", nm);
            f77_error(m);
            return;
        }
        f77_pure_ref(u, nm);
        if (u >= 0 && f77_can_inline(u)) {
            f77_inline_unit_body(u, addrs, nargs);
            return;
        }
    }
    cb = h_ncarg;
    nc = 0;
    {
        int ai;
        ai = 0;
        while (ai < nargs) {
            f77_carg(addrs[ai], 0);
            nc = nc + 1;
            ai = ai + 1;
        }
        for (ai = 0; ai < nargs; ai++) {
            if (lens[ai] < 0) continue;
            f77_carg(lens[ai], 0);
            nc = nc + 1;
        }
    }
    if (fptr >= 0) r = hi_emit(HI_CALLP, TY_INT, fptr, -1, nc, NULL);
    else {
        /* the name it links by: a hosted unit's, a USEd procedure's, the
         * specific a generic's actuals pick */
        int cu;
        int ds;
        cname = strdup(nm);
        cu = f77_find_unit(nm);
        ds = f77_sym_find(nm);
        if (cu >= 0) cname = f77_ulink[cu];
        else if (ds >= 0 && f77_sme[ds] >= 0) {
            int e;
            e = fe;                       /* picked above, for the actuals */
            if (e >= 0 && f77_me_pkind[e] != F77_UNIT_SUBR) { f77_error("a FUNCTION called as a SUBROUTINE"); e = -1; }
            if (e >= 0) cname = f77_me_str[e];
        } else if (ds >= 0 && f77_slink[ds]) cname = f77_slink[ds];
        r = hi_emit(HI_CALL, TY_INT, -1, -1, nc, cname);
    }
    h_cbase[r] = cb; f77_dtf_after(r);
    f77_tfree_to(f77_call_mk);                /* before the alternate returns branch */
    if (nalt > 0) {
        /* RETURN k in the callee comes back as k: branch to the k-th
         * label, fall through on 0 or out of range. */
        int i;
        for (i = 0; i < nalt; i++) {
            int c; int b_next;
            c = hi_emit(HI_SEQ, TY_INT, r, f77_iconst(i + 1), 0, NULL);
            b_next = hir_new_block();
            hi_emit(HI_BRC, TY_VOID, c, f77_label_blk(alts[i]), b_next, NULL);
            f77_cur_blk_live = 0;
            f77_begin_blk(b_next);
        }
    }
}


/* The rank and extents a CALL of an elemental SUBROUTINE goes over
 * (Fortran 95 12.7.3), those of the first array among its actuals; 0 for
 * any other CALL, -1 on error.  What is array-valued in the actuals is
 * evaluated here, before the loops. */
static int f77_call_shape(int skip, int *ext) {
    char nm[F77_MAX_NAME];
    int open; int end; int sy; int at;
    f77_scan_from(skip);
    if (lx_t != T_NAME) return 0;
    strcpy(nm, lex_name);
    f77_tok();
    if (lx_t != T_LP || !(f77_elemental_name(nm) || f77_is_mvbits(nm))) return 0;
    open = (int)(lx_rts - lx_stmt);
    end = f77_match_paren(open) - 1;
    f77_hoist(open + 1, &end);
    sy = f77_aex_first(open + 1, end, &at);
    if (sy < 0) return 0;
    return f77_aex_shape(sy, at, ext);
}

/* CALL: the TRANSFER temporaries its actuals made are freed after it.  An
 * elemental SUBROUTINE with an array among its actuals is called once for
 * each element. */
/* An ELEMENTAL SUBROUTINE called with arrays is called once for each
 * element, and what one call defines a later call's argument must not
 * read: an actual that is a value -- an expression, or an array under a
 * vector subscript, which no call may define -- is evaluated whole,
 * before the first call, when it names an array another actual hands the
 * procedure to define.  CALL DOUBLE(A(1:4) + 1, A(2:5)) doubled its own
 * results; so did MVBITS from A(IV) into A.  (Two designators of one
 * array that overlap are the program's error, 12.4.1.6.) */
static void f77_elem_call_values(int skip) {
    char nm[F77_MAX_NAME];
    int open; int nerr0;
    f77_scan_from(skip);
    if (lx_t != T_NAME) return;
    strcpy(nm, lex_name);
    f77_tok();
    if (lx_t != T_LP || !(f77_elemental_name(nm) || f77_is_mvbits(nm))) return;
    open = (int)(lx_rts - lx_stmt);
    nerr0 = f77_nerr;
    { int end; end = f77_match_paren(open) - 1; f77_vecsub_hoist(open + 1, &end); }
    for (;;) {
        F77Args A;
        int k; int j; int found;
        int base[F77_MAX_IARGS]; int value[F77_MAX_IARGS];
        if (f77_nerr > nerr0 || !f77_args_at(open, &A)) return;
        for (k = 0; k < A.n; k++) {
            int at;
            base[k] = f77_aex_first(A.from[k], A.to[k], &at);
            value[k] = base[k] >= 0 &&
                       !(at == A.from[k] && f77_text_is_operand(base[k], A.from[k], A.to[k]) &&
                         !f77_paren_has_vecsub_at(at + (int)strlen(f77_sname[base[k]])));
        }
        found = 0;
        for (k = 0; k < A.n && !found; k++) {
            if (!value[k]) continue;
            for (j = 0; j < A.n; j++) {
                int sj; int h;
                sj = base[j];
                if (j == k || sj < 0 || value[j]) continue;
                if (!f77_overlap_scan(A.from[k], A.to[k], sj,
                                      f77_sptr[sj] || f77_starg[sj] || f77_shidden[sj] || f77_sname[sj][0] == '%', 0, 1)) continue;
                h = f77_av_operand(A.from[k], A.to[k]);
                if (h < 0) return;
                f77_text_replace(A.from[k], A.to[k], h);
                found = 1;
                break;
            }
        }
        if (!found) return;
    }
}

static void f77_stmt_call(int skip) {
    int saved; int nt; int k;
    int ext[F77_MAX_RANK]; int c[F77_MAX_RANK];
    F77Loop lp[F77_MAX_RANK];
    F77AexSave asv;
    saved = f77_call_mk;
    f77_call_mk = f77_tfree_mark();
    f77_elem_call_values(skip);
    nt = f77_call_shape(skip, ext);
    if (nt > 0) {
        int outer;
        outer = f77_call_mk;
        f77_call_mk = f77_tfree_mark();              /* each call frees its own */
        for (k = nt - 1; k >= 0; k--)
            f77_loop_begin(&lp[k], f77_iconst(0), hi_emit(HI_ADDI, TY_INT, ext[k], -1, -1, NULL), f77_iconst(1));
        for (k = 0; k < nt; k++) c[k] = hi_emit(HI_LOAD, TY_INT, lp[k].idx, -1, 0, NULL);
        f77_aex_enter(&asv, nt, c, ext);
        f77_stmt_call1(skip);
        f77_aex_leave(&asv);
        for (k = 0; k < nt; k++) f77_loop_end(&lp[k]);
        f77_call_mk = outer;
    } else if (nt == 0) f77_stmt_call1(skip);
    f77_tfree_to(f77_call_mk);
    f77_call_mk = saved;
}

/* --- scalar dummy copy-in / copy-out ---------------------------------
 *
 * A by-reference scalar dummy is re-loaded through its address at every
 * use, and LICM cannot hoist those loads out of a loop that stores
 * through any other pointer, because it has no alias analysis.  In
 * DAXPY that costs two loads of DA on every iteration.
 *
 * Fortran, unlike C, says those loads ARE invariant: if a dummy
 * argument is assigned, no other name may be associated with the same
 * storage (F77 15.9.3.6).  DY is assigned, so DA cannot alias it.  This
 * is the rule that historically made Fortran faster than C on numeric
 * code, and it is available here for free.
 *
 * So each scalar dummy is copied into a local on entry and copied back
 * at every RETURN.  Copy-out keeps routines like SWAP correct; arrays
 * are left alone, since copying them would cost more than it saves.
 *
 * MEASURED A LOSS, so it is OFF by default (F77_COPYIN=1 to enable):
 * 2.14x clang without it, 3.09x with, and DAXPY's hot loop went from 17
 * instructions to 30.  The reason is not the idea but a deeper gap:
 * DOUBLE PRECISION locals are NEVER register-promoted in this compiler,
 * so the "local copy" is still a memory access -- no load is saved --
 * while the extra live values push the allocator into spilling.  A
 * program with one double and one integer emits twelve frame accesses.
 *
 * mem2reg refuses a double alloca because reaching its hi word takes
 * the alloca's address (ADDI base,4), which every promotion scan treats
 * as address-taken.  Promoting doubles needs PAIR-AWARE promotion --
 * one alloca becoming two SSA values -- and until that exists, copy-in
 * has nothing to win.
 *
 * The copies are emitted at the first EXECUTABLE statement rather than
 * at the header, because in a one-pass compiler the dummy's type is not
 * known until its declaration has been read -- and F77 requires all
 * declarations to precede executable statements, so that point is
 * exactly when every type is known. */
static int f77_decls_open;               /* still in the declaration part */

/* Compiling an ENTRY: the parent's whole text is compiled, and control
 * goes from the declarations straight to the ENTRY statement on
 * f77_entry_line.  A GO TO from after the ENTRY back into the text
 * before it is legal, and that text has to be there to go to.
 * 0 = not an ENTRY, 1 = branch not yet emitted, 2 = branched, the
 * parent's text before the ENTRY is being compiled, 3 = past it. */
static int f77_entry_state;
static int f77_entry_line;
static int f77_entry_blk;

static int f77_copyin_on = -1;

/* A local first seen in a host's executable text, named by its internal
 * procedures: static, as its declared locals are (f77_layout_static). */
static void f77_host_late(int t) {
    char *on;
    if (f77_urecur[f77_cur_unit]) {
        char m[F77_MAX_NAME + 80];
        sprintf(m, "%s: a RECURSIVE procedure's local in its internal procedures is not supported yet", f77_sname[t]);
        f77_error(m);
        return;
    }
    f77_sgidx[t] = f77_static_obj("f77s_", f77_sname[t], f77_storage_bytes(t), &on);
    f77_bind_static(t, on, 0);
    f77_sgoff[t] = 0;
    f77_ssaved[t] = 1;
    f77_shost[t] = !f77_save_all;
}

/* A host's table for its internal procedures (f77_shost 2): per entity,
 * the slot of its address, of an assumed length, of each run-time lower
 * bound and extent -- the values its procedures cannot know -- in a
 * frame array filled here, at the end of the declaration part.  Every
 * host of internal procedures has one (one word at least). */
static int f77_hslot_n;
static int f77_hslot_of[F77_MAX_SYM];
static void f77_host_table(void) {
    int s; int k; int n;
    if (f77_hc_host != f77_cur_unit || f77_inline_depth > 0) return;
    n = 0;
    for (s = f77_scope_base; s < f77_nsym; s++) {
        if (f77_shost[s] != 2) continue;
        n = n + 1 + (f77_sty[s] == TY_CHAR && f77_slen[s] < 0);
        for (k = 0; k < f77_srank[s]; k++) n = n + (f77_slov[s][k] >= 0) + (f77_sextv[s][k] >= 0);
    }
    f77_htab = f77_char_temp(4 * (n > 0 ? n : 1));
    n = 0;
    for (s = f77_scope_base; s < f77_nsym; s++) {
        if (f77_shost[s] != 2) continue;
        f77_hslot_of[s] = n;
        if (f77_shi[s] >= 0) hi_emit(HI_ADDI, HL_ADDR_TY, f77_shi[s], -1, 0, NULL);   /* both halves escape */
        f77_sstored[s] = 1;
        /* an ALLOCATABLE's or assumed-shape array's slot is its
         * descriptor's address, which the guard lets only an ADDI use */
        hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, f77_htab, -1, 4 * n++, NULL),
                f77_salloc[s] || f77_sashape[s] ? hi_emit(HI_ADDI, HL_ADDR_TY, f77_sval[s], -1, 0, NULL) : f77_sval[s], 0, NULL);
        if (f77_sty[s] == TY_CHAR && f77_slen[s] < 0)
            hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, f77_htab, -1, 4 * n++, NULL), f77_slenv[s], 0, NULL);
        for (k = 0; k < f77_srank[s]; k++) {
            if (f77_slov[s][k] >= 0)
                hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, f77_htab, -1, 4 * n++, NULL), f77_slov[s][k], 0, NULL);
            if (f77_sextv[s][k] >= 0)
                hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, f77_htab, -1, 4 * n++, NULL), f77_sextv[s][k], 0, NULL);
        }
    }
    f77_hslot_n = n;
}

/* The hidden last argument of a call to unit v: an internal procedure's
 * host table (the caller's own, as host or as a sibling); -1 for any
 * other callee. */
static int f77_host_extra(int v) {
    if (v < 0 || f77_uhost[v] < 0 || f77_ukind[f77_uhost[v]] == F77_UNIT_MODULE) return -1;
    if (f77_htab < 0) { f77_error("an internal procedure's host table is not here (an f77 defect)"); return f77_iconst(0); }
    return f77_htab;
}

static void f77_emit_copyin(void) {
    int i;
    /* REAL(WP) FUNCTION F: the kind the scan could not tell.  Each
     * procedure this unit contains learns its result's from the names
     * here, before anything in the unit or beside it refers to one; this
     * unit's own, from a name its own declarations or USEs gave. */
    if (f77_inline_depth == 0) {
        int u; int kt;
        for (u = 0; u < f77_nunit; u++) {
            if (f77_uhost[u] != f77_cur_unit || !f77_urpend[u] || !f77_ukname[u][0]) continue;
            if (f77_sym_find(f77_ukname[u]) < 0) continue;
            kt = f77_kind_named(f77_urty[u], f77_ukname[u], 0);
            if (kt >= 0) { f77_urty[u] = kt; f77_urpend[u] = 0; }
        }
        /* CHARACTER(LEN=N) FUNCTION F likewise, its length */
        for (u = 0; u < f77_nunit; u++) {
            int l;
            if (f77_uhost[u] != f77_cur_unit || f77_urlen[u] != F77_LEN_PEND || !f77_ultext[u][0]) continue;
            l = f77_len_text(f77_ultext[u]);
            if (l >= 0) f77_urlen[u] = l;
        }
        u = f77_cur_unit;
        if (f77_ukind[u] == F77_UNIT_FUNC && f77_urlen[u] == F77_LEN_PEND && f77_result_sym >= 0 &&
            f77_sty[f77_result_sym] == TY_CHAR) {
            /* this unit's own: its type statement has told it by now, or
             * the header's waited for the USEs */
            int l;
            l = f77_slen[f77_result_sym];
            if (l < 0 && f77_ultext[u][0]) l = f77_len_text(f77_ultext[u]);
            if (l < 0) { f77_error("this FUNCTION's CHARACTER length is not a constant known here"); l = 1; }
            f77_urlen[u] = l;
            f77_slen[f77_result_sym] = l;
        } else if (f77_ukind[u] == F77_UNIT_FUNC && f77_uhost[u] >= 0 && f77_urlen[u] >= 0 && f77_ultext[u][0] &&
                   f77_result_sym >= 0 && f77_sty[f77_result_sym] == TY_CHAR &&
                   f77_len_text(f77_ultext[u]) != f77_urlen[u]) {
            /* told by the host's names, to the procedures beside this one
             * too; this one's USEs have another of the name */
            f77_error("the length of this FUNCTION's result is one in its host and another here");
        }
        if (f77_ukind[u] == F77_UNIT_FUNC && f77_uhosted[u] && !f77_urpend[u] && f77_result_sym >= 0 &&
            f77_sty[f77_result_sym] != f77_urty[u]) {
            /* REAL(WP) :: F in it likewise, WP the host's to the scan */
            f77_error("the kind of this FUNCTION's result is one in its host and another here");
        }
        if (f77_ukind[u] == F77_UNIT_FUNC && f77_ukname[u][0] && f77_result_sym >= 0) {
            kt = f77_kind_named(f77_sty[f77_result_sym], f77_ukname[u], 1);
            if (kt >= 0 && f77_urpend[u]) {
                if (kt == TY_DCPLX)                  /* bound with a hidden argument, or without */
                    f77_error("this FUNCTION's result kind must be known where its header is");
                f77_sty[f77_result_sym] = kt;
                f77_realloc_sym(f77_result_sym);
                f77_urty[u] = kt;
                f77_urpend[u] = 0;
            } else if (kt >= 0 && kt != f77_urty[u])
                f77_error("the kind of this FUNCTION's result is one in its host and another here");
        }
    }
    /* The declaration part is closing: every member's type and shape
     * is final, so COMMON blocks and SAVEd locals can be laid out. */
    if (f77_result_sym >= 0 && f77_sty[f77_result_sym] == TY_DERIVED && f77_sdt[f77_result_sym] < 0) {
        /* a TYPE(name) FUNCTION whose type its USEs gave */
        f77_sdt[f77_result_sym] = f77_dt_find(f77_urtn[f77_cur_unit]);
        if (f77_sdt[f77_result_sym] < 0) {
            char m[F77_MAX_NAME + 40];
            sprintf(m, "no derived type %s here", f77_urtn[f77_cur_unit]);
            f77_error(m);
        }
    }
    if (f77_result_sym >= 0 && f77_sty[f77_result_sym] == TY_DERIVED) f77_urdt[f77_cur_unit] = f77_sdt[f77_result_sym] + 1;
    f77_layout_static();
    f77_place_large();
    f77_host_table();
    f77_dta_entry();
    /* An array-valued FUNCTION: callers took its value for a scalar and
     * stored it to every element of the target (found 2026-11-09). */
    if (f77_result_sym >= 0 && f77_inline_depth == 0) {
        int rr;
        rr = f77_urrank[f77_cur_unit];
        /* a scalar POINTER result was taken for the value: its slot's
         * address went back as the structure's (found 2026-11-09) */
        if (f77_srank[f77_result_sym] == 0 && (f77_sptr[f77_result_sym] || f77_salloc[f77_result_sym]))
            f77_error("an ALLOCATABLE or POINTER FUNCTION result is not supported");
        else if (f77_srank[f77_result_sym] > 0 && rr == 0)
            f77_error("an array-valued FUNCTION is not supported yet");
        else if (rr > 0 && (f77_salloc[f77_result_sym] || f77_sashape[f77_result_sym]))
            f77_error("an ALLOCATABLE or POINTER FUNCTION result is not supported");
        else if (rr > 0 && f77_srank[f77_result_sym] != rr)
            f77_error("the FUNCTION result's rank is not what its declarations said");
    }
    if (f77_copyin_on < 0) f77_copyin_on = getenv("F77_COPYIN") ? 1 : 0;
    if (!f77_copyin_on) { f77_decls_open = 0; f77_ci_n = 0; return; }
    int s;
    int a;
    int v;
    int hi;
    f77_decls_open = 0;
    i = 0;
    while (i < f77_ci_n) {
        s = f77_ci_sym[i];
        a = f77_ci_addr[i];
        if (f77_srank[s] == 0) {
            /* Give the symbol real local storage and seed it --
             * through f77_realloc_sym, so a double copy gets the
             * SPLIT lo/hi slots every declared local gets.  The
             * 2026-08-27 measurement that sank copy-in predates the
             * split: the copy was one 8-byte alloca, reached by
             * ADDI base,4, address-taken, never promoted -- so no
             * load was saved while the extra live values spilled. */
            hi = -1;
            v = f77_load_at(a, f77_mty(s));
            hi = ex_hi;
            f77_sarg[s] = 0;
            f77_frame = f77_frame + 4;
            f77_sval[s] = hi_emit(HI_ALLOCA, TY_INT, -1, -1,
                                  0 - f77_frame, NULL);
            f77_alloca_add(f77_sval[s], 0 - f77_frame);
            f77_realloc_sym(s);
            f77_store_sym_val(s, v, f77_sty[s], hi);
            i = i + 1;
        } else {
            /* An array dummy keeps its by-reference binding. */
            f77_ci_sym[i] = f77_ci_sym[f77_ci_n - 1];
            f77_ci_addr[i] = f77_ci_addr[f77_ci_n - 1];
            f77_ci_n = f77_ci_n - 1;
        }
    }
}

/* Write the local copies back through their original addresses. */
static void f77_emit_copyout(void) {
    int i;
    int s;
    int v;
    i = 0;
    while (i < f77_ci_n) {
        s = f77_ci_sym[i];
        if (!f77_sarg[s]) {
            v = f77_load_sym(s);
            f77_store_at(f77_ci_addr[i], f77_mty(s), v, f77_sty[s], ex_hi);
        }
        i = i + 1;
    }
}

static int f77_urty_of(int u) {
    if (f77_urpend[u]) {
        char m[160];
        sprintf(m, "the result kind of %s is not known where it is referenced", f77_uname[u]);
        f77_error(m);
    }
    return f77_urty[u];
}

/* Index of the FUNCTION unit called `nm`, or -1.  Phase 1 records every
 * unit in the file before any of them is compiled, so a call can be
 * resolved even when the callee appears later in the source. */
/* Any program unit with this name -- SUBROUTINE or FUNCTION. */
/* Does unit `from` see hosted unit u by name: is u's host `from` or one
 * of `from`'s hosts?  (A procedure sees its own host's procedures, and an
 * internal procedure its host's siblings.) */
static int f77_unit_sees(int from, int u) {
    int h;
    if (f77_uhost[u] < 0) return 1;
    for (h = from; h >= 0; h = f77_uhost[h])
        if (h == f77_uhost[u]) return 1;
    return 0;
}

/* Is hosted unit i, a module's or a host's procedure called nm, hidden
 * from the current unit by what the unit itself says of the name: a USE
 * of another entity so called, or a declaration of its own (14.6.1.3)?
 * (INTEGER :: C made C no local while a sibling was called C: the
 * sibling was passed, or called, in the variable's place.) */
static int f77_unit_hidden(int i, char *nm) {
    int s;
    if (f77_uhost[i] < 0 || i == f77_cur_unit || f77_uhost[i] == f77_cur_unit) return 0;
    s = f77_sym_find(nm);
    if (s < 0) return 0;
    if (f77_sme[s] >= 0) return f77_sassoc[s] == 2;
    return f77_styped[s] && !f77_sassoc[s] && !f77_sexternal[s];
}

static int f77_find_unit(char *nm) {
    int i;
    int found;
    found = -1;
    i = 0;
    while (i < f77_nunit) {
        if (f77_ukind[i] != F77_UNIT_PROGRAM && f77_ukind[i] != F77_UNIT_MODULE &&
            strcmp(f77_uname[i], nm) == 0 && f77_unit_sees(f77_cur_unit, i) && !f77_unit_hidden(i, nm)) {
            /* the innermost: an internal procedure hides an external of its name */
            if (found < 0 || f77_uhost[i] >= 0) found = i;
        }
        i = i + 1;
    }
    return found;
}

/* The FUNCTION called nm, or -1: of several, the nearest the current
 * unit sees -- its own internal procedure (or its host's) before its
 * module's, that before an external, and those before a FUNCTION some
 * other module holds.  (The first of the name was taken: S1() in a
 * procedure with an internal S1 called a module's S1 that came earlier
 * in the file.) */
static int f77_find_func(char *nm) {
    int i; int found; int best; int r;
    found = -1; best = -1;
    for (i = 0; i < f77_nunit; i++) {
        if (f77_ukind[i] != F77_UNIT_FUNC || strcmp(f77_uname[i], nm) != 0 || f77_unit_hidden(i, nm)) continue;
        r = f77_uhost[i] < 0 ? 1 : !f77_unit_sees(f77_cur_unit, i) ? 0 :
            f77_ukind[f77_uhost[i]] == F77_UNIT_MODULE ? 2 : 3;
        if (r > best) { best = r; found = i; }
    }
    return found;
}

/* --- modules (Fortran 90) ---------------------------------------------
 *
 * A module is a table of entities: its PARAMETERs, its procedures (link
 * name, result type, the dummies' types) and its generic interfaces.  A
 * module of this file fills it as it is compiled -- the specification
 * part at its CONTAINS or END (f77_mod_snapshot), each procedure at the
 * end of its own unit (f77_mod_proc) -- and f77_mod_write leaves it in
 * NAME.mod, in text, for USE in later compilations (f77_mod_read).
 * Module procedures see the table by host association, a USE by name.
 * What a module may not hold yet -- variables, interface bodies -- is
 * refused there. */
static int f77_mod_find(char *nm) {
    int i;
    for (i = 0; i < f77_nmod; i++) if (strcmp(f77_mod_name[i], nm) == 0) return i;
    return -1;
}
static int f77_mod_new(char *nm, int unit) {
    if (f77_nmod >= F77_MAX_MOD) { f77_error("too many modules"); return -1; }
    strcpy(f77_mod_name[f77_nmod], nm);
    f77_mod_unit[f77_nmod] = unit;
    f77_nmod = f77_nmod + 1;
    return f77_nmod - 1;
}
static int f77_me_new(int m, char *nm, int kind) {
    int e;
    if (f77_nme >= F77_MAX_MODENT) { f77_error("too many module entities"); return -1; }
    e = f77_nme;
    f77_nme = f77_nme + 1;
    f77_me_mod[e] = m;
    f77_me_home[e] = m;
    strcpy(f77_me_name[e], nm);
    f77_me_kind[e] = kind;
    f77_me_ty[e] = TY_INT; f77_me_log[e] = 0; f77_me_nar[e] = 0; f77_me_ival[e] = 0;
    f77_me_d[e] = 0.0; f77_me_d2[e] = 0.0; f77_me_str[e] = NULL;
    f77_me_pkind[e] = 0; f77_me_nargs[e] = 0; f77_me_rrank[e] = 0; f77_me_private[e] = 0; f77_me_dnames[e] = NULL; f77_me_iface[e] = 0; f77_me_elem[e] = 0; f77_me_vdt[e] = -1; f77_me_pa[e] = -1; f77_me_pan[e] = -1;
    { int q; for (q = 0; q < 16; q++) f77_me_argdt[e][q] = -1; }
    return e;
}

/* A copy in module m, named nm, of procedure or generic entity o. */
static int f77_me_copy(int m, char *nm, int o) {
    int e;
    e = f77_me_new(m, nm, f77_me_kind[o]);
    if (e < 0) return -1;
    f77_me_home[e] = f77_me_home[o];
    f77_me_ty[e] = f77_me_ty[o]; f77_me_log[e] = f77_me_log[o];
    f77_me_str[e] = f77_me_str[o]; f77_me_pkind[e] = f77_me_pkind[o];
    f77_me_nargs[e] = f77_me_nargs[o];
    f77_me_ival[e] = f77_me_ival[o]; f77_me_rrank[e] = f77_me_rrank[o]; f77_me_dnames[e] = f77_me_dnames[o];
    f77_me_iface[e] = f77_me_iface[o]; f77_me_elem[e] = f77_me_elem[o];
    memcpy(f77_me_argty[e], f77_me_argty[o], sizeof(f77_me_argty[o]));
    memcpy(f77_me_argdt[e], f77_me_argdt[o], sizeof(f77_me_argdt[o]));
    return e;
}
static int f77_me_find(int m, char *nm) {
    int e;
    for (e = 0; e < f77_nme; e++)
        if (f77_me_mod[e] == m && strcmp(f77_me_name[e], nm) == 0) return e;
    return -1;
}

/* The specification part of the module compiled as unit u, at its
 * CONTAINS or END: its PARAMETERs, and the generics its INTERFACE blocks
 * named. */
/* Is nm PRIVATE in module m: said so, or not said PUBLIC under PRIVATE alone? */
static int f77_mod_private(int m, char *nm) {
    int k;
    for (k = 0; k < f77_nvis; k++)
        if (f77_vis_mod[k] == m && strcmp(f77_vis_name[k], nm) == 0) return f77_vis_priv[k];
    return m < 64 ? f77_mvis_default[m] : 0;
}

/* An entity's name as its source spells it: OPERATOR(op) and
 * ASSIGNMENT(=) for the generics f77_op_spec names. */
static char *f77_ent_disp(char *nm) {
    static char b[2][F77_MAX_NAME + 16];
    static int w;
    w = !w;
    if (strncmp(nm, "OP:", 3) == 0) sprintf(b[w], "OPERATOR(%s)", nm + 3);
    else if (strcmp(nm, "ASG:") == 0) strcpy(b[w], "ASSIGNMENT(=)");
    else return nm;
    return b[w];
}

/* nm said PUBLIC (priv 0) or PRIVATE in the module being compiled. */
static void f77_vis_note(char *nm, int priv) {
    int k;
    char m[F77_MAX_NAME + 60];
    if (f77_ukind[f77_cur_unit] != F77_UNIT_MODULE) { f77_error("PUBLIC and PRIVATE are a module's"); return; }
    for (k = 0; k < f77_nvis; k++)
        if (f77_vis_mod[k] < 0 && strcmp(f77_vis_name[k], nm) == 0) {
            sprintf(m, "%s is said PUBLIC or PRIVATE twice", f77_ent_disp(nm));
            f77_error(m);
            return;
        }
    if (f77_nvis >= F77_MAX_VIS) { f77_error("too many PUBLIC and PRIVATE names"); return; }
    strcpy(f77_vis_name[f77_nvis], nm);
    f77_vis_priv[f77_nvis] = priv;
    f77_vis_mod[f77_nvis] = -1;
    f77_nvis = f77_nvis + 1;
}

static int f77_op_spec(char *out);
/* PUBLIC or PRIVATE, alone (the module's default) or with a list of its
 * entities, [::] before it. */
static void f77_stmt_access(int priv, int skip) {
    if (f77_ukind[f77_cur_unit] != F77_UNIT_MODULE) { f77_error("PUBLIC and PRIVATE are a module's"); return; }
    if (!f77_decls_open) { f77_error("PUBLIC and PRIVATE are specification statements"); return; }
    if (skip >= lx_stmt_len) {
        f77_vis_default = priv;
        return;
    }
    if (strncmp(lx_stmt + skip, "::", 2) == 0) skip = skip + 2;
    f77_scan_from(skip);
    for (;;) {
        char nm[F77_MAX_NAME];
        if (lx_t != T_NAME) { f77_error("expected a name in PUBLIC or PRIVATE"); return; }
        if (f77_op_spec(nm)) f77_vis_note(nm, priv);
        else { f77_vis_note(lex_name, priv); f77_tok(); }
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
}

static void f77_mod_snapshot(int u) {
    int m;
    int s;
    int g;
    m = f77_mod_find(f77_uname[u]);
    if (m < 0) m = f77_mod_new(f77_uname[u], u);
    if (m < 0) return;
    {
        /* its interface bodies, for its users */
        int ib; int o;
        char key[24];
        sprintf(key, "@%d", u);
        ib = f77_mod_find(key);
        for (o = 0; ib >= 0 && o < f77_nme; o++) {
            int e;
            if (f77_me_mod[o] != ib) continue;
            e = f77_me_copy(m, f77_me_name[o], o);
            if (e < 0) return;
            f77_me_home[e] = m;
            f77_me_iface[e] = 1;
        }
    }
    {
        /* the procedures and generics it has by USE, for its users too
         * (F90 11.3.2): a generic's specifics copied under hidden names
         * ($n), so that its list names entities of this module */
        int nh;
        nh = 0;
        for (s = f77_scope_base; s < f77_nsym; s++) {
            int o; int e;
            o = f77_sme[s];
            if (o < 0 || f77_me_iface[o] || f77_me_mod[o] == m) continue;
            if (f77_me_kind[o] == F77_ME_PROC) {
                e = f77_me_copy(m, f77_sname[s], o);
                if (e < 0) return;
                f77_me_home[e] = m;
                f77_me_private[e] = f77_mod_private(m, f77_sname[s]);
            } else if (f77_me_kind[o] == F77_ME_GENERIC) {
                char *p; char *lst; size_t l;
                lst = (char *)malloc(16 * (strlen(f77_me_str[o]) + 16));
                lst[0] = 0; l = 0;
                p = f77_me_str[o];
                while (*p) {
                    char nm[F77_MAX_NAME]; char hn[24]; int sp; int h;
                    sp = f77_gen_item(&p, f77_me_home[o], nm);
                    if (sp < 0) continue;
                    sprintf(hn, "$%d", ++nh);
                    h = f77_me_copy(m, hn, sp);
                    if (h < 0) return;
                    f77_me_home[h] = m;
                    f77_me_private[h] = 1;
                    if (l) lst[l++] = ' ';
                    strcpy(lst + l, hn);
                    l = l + strlen(hn);
                }
                e = f77_me_new(m, f77_sname[s], F77_ME_GENERIC);
                if (e < 0) return;
                f77_me_str[e] = lst;
                f77_me_private[e] = f77_mod_private(m, f77_sname[s]);
            }
        }
    }
    for (s = f77_scope_base; s < f77_nsym; s++) {
        int e;
        if (!f77_sparam[s]) {
            int k;
            if (f77_sexternal[s] || f77_sintrinsic[s] || f77_sme[s] >= 0 || f77_slink[s]) continue;
            if (!f77_scom[s] || f77_sgidx[s] < 0 || f77_adjustable(s) || f77_sassz[s]) {
                char msg[160];
                sprintf(msg, "%s: a module variable of no constant shape", f77_sname[s]);
                f77_error(msg);
                continue;
            }
            e = f77_me_new(m, f77_sname[s], F77_ME_VAR);
            if (e < 0) return;
            f77_me_ty[e] = f77_sty[s];
            f77_me_log[e] = f77_slog[s];
            f77_me_nar[e] = f77_snar[s];
            f77_me_ival[e] = f77_sty[s] == TY_CHAR ? f77_slen[s] : 0;
            f77_me_rrank[e] = f77_srank[s];
            f77_me_alloc[e] = (f77_salloc[s] ? 1 : f77_sptr[s] ? 2 : 0) | (f77_starg[s] ? 4 : 0) | (f77_sparr[s] ? 8 : 0);
            f77_me_pa[e] = f77_sparr[s] ? f77_sparr_at[s] : -1;
            f77_me_pan[e] = f77_sparr[s] && f77_sty[s] == TY_DERIVED ? f77_sparr_cnt[s] : -1;
            f77_me_vdt[e] = f77_sdt[s];
            f77_me_off[e] = f77_sgoff[s];
            f77_me_str[e] = strdup(ps_gname[f77_sgidx[s]]);
            for (k = 0; k < f77_srank[s]; k++) { f77_me_lo[e][k] = f77_slo[s][k]; f77_me_ext[e][k] = f77_sext[s][k]; }
            continue;
        }
        e = f77_me_new(m, f77_sname[s], F77_ME_PARAM);
        if (e < 0) return;
        f77_me_ty[e] = f77_sty[s];
        f77_me_log[e] = f77_slog[s];
        f77_me_ival[e] = f77_sty[s] == TY_CHAR ? f77_slen[s] : f77_spival[s];
        f77_me_d[e] = f77_spdval[s];
        f77_me_d2[e] = f77_spdval2[s];
        if (f77_sty[s] == TY_CHAR) {
            int k;
            k = f77_spstr[s];
            f77_me_str[e] = (char *)malloc((size_t)lex_str_len[k] + 1);
            memcpy(f77_me_str[e], lex_strpool + lex_str_off[k], (size_t)lex_str_len[k]);
            f77_me_str[e][lex_str_len[k]] = 0;
        }
    }
    for (g = 0; g < f77_ndtv; g++) {
        /* its types, and those it USEs */
        int e;
        e = f77_me_new(m, f77_dtv_name[g], F77_ME_TYPE);
        if (e < 0) return;
        f77_me_ival[e] = f77_dtv[g];
    }
    for (g = 0; g < f77_gi_n; g++) {
        int e;
        e = f77_me_new(m, f77_gi_name[g], F77_ME_GENERIC);
        if (e < 0) return;
        f77_me_str[e] = strdup(f77_gi_spec[g]);
    }
    f77_gi_n = 0;
    /* PUBLIC and PRIVATE: kept for the module's procedures, entered after
     * it; its entities so far marked */
    if (m < 64) f77_mvis_default[m] = f77_vis_default;
    for (g = 0; g < f77_nvis; g++) if (f77_vis_mod[g] < 0) f77_vis_mod[g] = m;
    f77_vis_default = 0;
    {
        int e;
        for (e = 0; e < f77_nme; e++)
            if (f77_me_mod[e] == m && f77_me_name[e][0] != '$') f77_me_private[e] = f77_mod_private(m, f77_me_name[e]);
    }
}

/* A module procedure, unit u, compiled: its entry in its module's
 * table.  The dummies are read from the header again, now that the
 * unit's declarations have typed them. */
static void f77_mod_proc(int u) {
    int m;
    int e;
    int n;
    m = f77_mod_find(f77_uname[f77_uhost[u]]);
    if (m < 0) return;
    e = f77_me_new(m, f77_uname[u], F77_ME_PROC);
    if (e < 0) return;
    f77_me_str[e] = strdup(f77_ulink[u]);
    f77_me_pkind[e] = f77_ukind[u];
    f77_me_ty[e] = f77_ukind[u] == F77_UNIT_FUNC ? f77_urty[u] : TY_INT;
    f77_me_log[e] = f77_urlog[u];
    f77_me_nar[e] = f77_ukind[u] == F77_UNIT_FUNC ? f77_urnar[u] : 0;
    f77_me_rrank[e] = f77_ukind[u] == F77_UNIT_FUNC ? f77_urrank[u] : 0;
    f77_me_elem[e] = f77_uelem[u];
    f77_me_private[e] = f77_mod_private(m, f77_uname[u]);
    if (f77_ukind[u] == F77_UNIT_FUNC && f77_urty[u] == TY_DERIVED)
        f77_me_ival[e] = f77_result_sym >= 0 ? f77_sdt[f77_result_sym] : -1;    /* the result's type */
    if (f77_ukind[u] == F77_UNIT_FUNC && f77_urty[u] == TY_CHAR) {
        /* its callers pass the result's buffer, of the length it has */
        if (f77_urlen[u] < 0) { f77_error("a module FUNCTION of assumed CHARACTER length is not supported"); return; }
        f77_me_ival[e] = f77_urlen[u];
    }
    lx_pos = f77_upos[u];
    lx_line = f77_uline[u];
    n = 0;
    if (f77_next_stmt()) {
        f77_scan_from(f77_uentry_parent[u] >= 0 ? 5 : f77_ukind[u] == F77_UNIT_SUBR ? 10 : f77_function_skip());
        if (lx_t == T_NAME) f77_tok();
        if (lx_t == T_LP) {
            f77_tok();
            while (lx_t == T_NAME || lx_t == T_STAR) {
                int s;
                int t;
                t = -1;
                if (lx_t == T_NAME) {
                    s = f77_sym_find(lex_name);
                    if (s >= 0) t = f77_sym_argty(s);
                    if (s >= 0 && n < 16 && f77_sty[s] == TY_DERIVED) f77_me_argdt[e][n] = f77_sdt[s];
                    if (n < 16) {
                        char *o;
                        int l;
                        o = f77_me_dnames[e];
                        l = o ? (int)strlen(o) : 0;
                        f77_me_dnames[e] = (char *)realloc(o, (size_t)l + strlen(lex_name) + 2);
                        if (l) f77_me_dnames[e][l++] = ' ';
                        strcpy(f77_me_dnames[e] + l, lex_name);
                    }
                }
                if (n < 16) f77_me_argty[e][n] = t;
                n = n + 1;
                f77_tok();
                if (lx_t != T_COMMA) break;
                f77_tok();
            }
        }
    }
    f77_me_nargs[e] = n;
}

/* Is nm an internal procedure the current unit sees -- its own, or, in
 * an internal procedure, its host's?  The name is then that procedure
 * there, whatever a module or the host calls by it (14.6.1.3). */
static int f77_internal_named(char *nm) {
    int i;
    for (i = 0; i < f77_nunit; i++)
        if (f77_uhost[i] >= 0 && f77_ukind[f77_uhost[i]] != F77_UNIT_MODULE &&
            strcmp(f77_uname[i], nm) == 0 && f77_unit_sees(f77_cur_unit, i)) return 1;
    return 0;
}

/* Entity e of a module under the name `local` in the current unit. */
static void f77_me_bind(int e, char *local) {
    int s;
    if (f77_internal_named(local)) return;
    if (f77_me_kind[e] == F77_ME_PARAM) {
        s = f77_sym(local);
        f77_sassoc[s] = f77_me_assoc;
        f77_sparam[s] = 1;
        f77_sty[s] = f77_me_ty[e];
        f77_styped[s] = 1;
        f77_slog[s] = f77_me_log[e];
        f77_spival[s] = f77_me_ty[e] == TY_CHAR ? 0 : f77_me_ival[e];
        f77_spdval[s] = f77_me_d[e];
        f77_spdval2[s] = f77_me_d2[e];
        if (f77_me_ty[e] == TY_CHAR) {
            f77_slen[s] = f77_me_ival[e];
            f77_spstr[s] = f77_intern_str(f77_me_str[e], f77_me_ival[e]);
        }
        return;
    }
    if (f77_me_kind[e] == F77_ME_PROC) {
        s = f77_sym(local);
        f77_sexternal[s] = 1;
        f77_styped[s] = 1;
        f77_sty[s] = f77_me_ty[e];
        f77_slog[s] = f77_me_log[e];
        f77_slink[s] = f77_me_str[e];
        f77_sme[s] = e;
        f77_sassoc[s] = f77_me_assoc;       /* a USE's hides the host's procedure of the name */
        if (f77_me_ty[e] == TY_CHAR) f77_slen[s] = f77_me_ival[e];     /* a CHARACTER FUNCTION's result */
        return;
    }
    if (f77_me_kind[e] == F77_ME_VAR) {
        /* its storage in the module's block, as a COMMON member's */
        int b; int k; int g; int end;
        s = f77_sym(local);
        f77_sassoc[s] = f77_me_assoc;
        f77_sty[s] = f77_me_ty[e];
        f77_styped[s] = 1;
        f77_slog[s] = f77_me_log[e];
        f77_snar[s] = f77_me_nar[e];
        if (f77_me_ty[e] == TY_CHAR) f77_slen[s] = f77_me_ival[e];
        f77_srank[s] = f77_me_rrank[e];
        for (k = 0; k < f77_me_rrank[e]; k++) {
            f77_slo[s][k] = f77_me_lo[e][k]; f77_sext[s][k] = f77_me_ext[e][k];
            f77_slov[s][k] = -1; f77_sextv[s][k] = -1; f77_sextsym[s][k] = -1;
        }
        f77_sassz[s] = 0;
        f77_salloc[s] = (f77_me_alloc[e] & 3) == 1;
        f77_sptr[s] = (f77_me_alloc[e] & 3) == 2;
        f77_starg[s] = (f77_me_alloc[e] & 4) != 0;
        f77_sparr[s] = (f77_me_alloc[e] & 8) != 0;           /* a PARAMETER array, read-only */
        f77_sparr_at[s] = f77_me_pa[e];
        f77_sparr_cnt[s] = f77_me_pan[e];
        if (f77_sptr[s] && f77_srank[s] > 0) f77_sashape[s] = 1;     /* a pointer array: its descriptor */
        f77_sdt[s] = f77_me_vdt[e];
        if (strncmp(f77_me_str[e], "f77c_", 5) == 0) {
            b = f77_cblk_find(f77_me_str[e] + 5);       /* a module's block, or a COMMON block */
            g = f77_cblk_gidx[b];
            f77_bind_static(s, f77_cblk_name[b], f77_me_off[e]);
        } else {
            /* a host's static (its internal procedures, in its file) */
            for (g = 0; g < ps_nglobals; g++) if (strcmp(ps_gname[g], f77_me_str[e]) == 0) break;
            if (g == ps_nglobals) { f77_error("a host's static is not here (an f77 defect)"); return; }
            f77_bind_static(s, ps_gname[g], f77_me_off[e]);
        }
        f77_scom[s] = 1;
        f77_sgidx[s] = g;
        f77_sgoff[s] = f77_me_off[e];
        f77_sstored[s] = 1;
        if (f77_salloc[s]) f77_ssaved[s] = 1;
        end = f77_me_off[e] + f77_storage_bytes(s);
        if (end > ps_gsize[g]) ps_gsize[g] = end;
        return;
    }
    if (f77_me_kind[e] == F77_ME_TYPE) {
        f77_dt_see_as(f77_me_ival[e], local);          /* by the name the USE gives it */
        return;
    }
    if (f77_me_kind[e] == F77_ME_HVAR) {
        /* through the host's table, once the hidden argument is bound
         * (f77_bind_hvars); its own dummy of the name hides it */
        int k;
        if (f77_htab < 0 || f77_sym_find(local) >= 0) return;
        s = f77_sym(local);
        f77_sassoc[s] = 1;
        f77_sarg[s] = 1;                          /* the host's: storage by address */
        f77_sty[s] = f77_me_ty[e];
        f77_styped[s] = 1;
        f77_slog[s] = f77_me_log[e];
        f77_snar[s] = f77_me_nar[e];
        f77_sval[s] = hi_emit(HI_LOAD, HL_ADDR_TY, hi_emit(HI_ADDI, HL_ADDR_TY, f77_htab, -1, 4 * f77_me_off[e], NULL), -1, 0, NULL);
        if (f77_me_ty[e] == TY_CHAR) {
            f77_slen[s] = f77_me_lenslot[e] >= 0 ? -1 : f77_me_ival[e];
            if (f77_me_lenslot[e] >= 0)
                f77_slenv[s] = hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, f77_htab, -1, 4 * f77_me_lenslot[e], NULL), -1, 0, NULL);
        }
        f77_srank[s] = f77_me_rrank[e];
        f77_sashape[s] = f77_me_ashape[e];
        f77_salloc[s] = (f77_me_alloc[e] & 3) == 1;
        f77_sptr[s] = (f77_me_alloc[e] & 3) == 2;
        f77_starg[s] = (f77_me_alloc[e] & 4) != 0;
        f77_sdt[s] = f77_me_vdt[e];
        f77_sassz[s] = 0;
        for (k = 0; k < f77_me_rrank[e]; k++) {
            int lo; int ex;
            lo = f77_me_lo[e][k]; ex = f77_me_ext[e][k];
            f77_slo[s][k] = lo < 0 ? 1 : lo;
            f77_slov[s][k] = lo < 0 ? hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, f77_htab, -1, 4 * (-lo - 1), NULL), -1, 0, NULL) : -1;
            if (ex == 0x7fffffff) { f77_sassz[s] = 1; f77_sext[s][k] = 1; f77_sextv[s][k] = -1; }
            else {
                f77_sext[s][k] = ex < 0 ? 1 : ex;
                f77_sextv[s][k] = ex < 0 ? hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, f77_htab, -1, 4 * (-ex - 1), NULL), -1, 0, NULL) : -1;
            }
        }
        return;
    }
    /* a generic: resolved where it is referenced */
    s = f77_sym_find(local);
    if (s >= 0 && f77_sme[s] >= 0 && f77_sme[s] != e && f77_me_kind[f77_sme[s]] == F77_ME_GENERIC) {
        /* one of the name already: the two are one generic (F90 11.3.2),
         * each item qualified by the module it is found in */
        int o; int mm; int k; char *lst; size_t cap; size_t l;
        int gg[2];
        o = f77_sme[s];
        mm = f77_mod_find("@merged");
        if (mm < 0) mm = f77_mod_new("@merged", -1);
        cap = strlen(f77_me_str[o]) + strlen(f77_me_str[e]) + 64;
        lst = (char *)malloc(cap);
        lst[0] = 0; l = 0;
        gg[0] = o; gg[1] = e;
        for (k = 0; k < 2; k++) {
            char *p; char nm[F77_MAX_NAME + 16];
            p = f77_me_str[gg[k]];
            while (*p) {
                int n;
                n = 0;
                while (*p && *p != ' ' && n < F77_MAX_NAME - 1) nm[n++] = *p++;
                nm[n] = 0;
                while (*p == ' ') p++;
                if (!strchr(nm, '@')) sprintf(nm + n, "@%d", f77_me_home[gg[k]]);
                {
                    /* once, when both have it */
                    char *q; size_t nl;
                    nl = strlen(nm);
                    q = strstr(lst, nm);
                    while (q && !((q == lst || q[-1] == ' ') && (q[nl] == ' ' || q[nl] == 0))) q = strstr(q + 1, nm);
                    if (q) continue;
                    if (l + nl + 2 > cap) { cap = cap * 2 + nl; lst = (char *)realloc(lst, cap); }
                    if (l) lst[l++] = ' ';
                    strcpy(lst + l, nm);
                    l = l + nl;
                }
            }
        }
        if (mm >= 0) {
            int ne;
            for (ne = 0; ne < f77_nme; ne++)            /* made so before: that one */
                if (f77_me_mod[ne] == mm && strcmp(f77_me_name[ne], local) == 0 && strcmp(f77_me_str[ne], lst) == 0) break;
            if (ne < f77_nme) { free(lst); f77_sme[s] = ne; return; }
            ne = f77_me_new(mm, local, F77_ME_GENERIC);
            if (ne >= 0) {
                f77_me_str[ne] = lst;
                f77_me_home[ne] = -1;
                f77_sme[s] = ne;
            }
        }
        return;
    }
    s = f77_sym(local);
    f77_sexternal[s] = 1;
    f77_styped[s] = 1;
    f77_sme[s] = e;
}

/* An internal procedure's host variables through the table, once the
 * table's hidden argument is bound. */
static void f77_bind_hvars(int m) {
    int e;
    f77_me_assoc = 1;
    for (e = 0; e < f77_nme; e++)
        if (f77_me_mod[e] == m && f77_me_kind[e] == F77_ME_HVAR) f77_me_bind(e, f77_me_name[e]);
    f77_me_assoc = 2;
}

/* The whole of module m, as host association or a USE without ONLY
 * gives it. */
static void f77_mod_bind_all(int m) {
    int e;
    f77_me_assoc = 1;
    for (e = 0; e < f77_nme; e++)
        if (f77_me_mod[e] == m) f77_me_bind(e, f77_me_name[e]);
    f77_me_assoc = 2;
}

/* A host of internal procedures keeps, after it is compiled, its
 * PARAMETERs as a table of its own (named #u, a name no module has) and
 * the names of its other entities.  Its internal procedures get the
 * PARAMETERs; a name of the others they take implicitly would be host
 * association with a variable, which is refused, not made a local. */
static char  f77_host_keybuf[16];
static char *f77_host_key(int u) { sprintf(f77_host_keybuf, "#%d", u); return f77_host_keybuf; }
static char  f77_hostnames[F77_MAX_SYM][F77_MAX_NAME];
static int   f77_hostnames_n;
static char  f77_uhn_pool[F77_MAX_UNIT][4096];   /* a host's other names, space-separated */
static void f77_host_save(int u) {
    int m;
    int s;
    int k;
    m = f77_mod_find(f77_host_key(u));
    if (m < 0) m = f77_mod_new(f77_host_key(u), u);
    if (m < 0) return;
    for (k = 0; k < f77_ndtv; k++) {
        /* the types it sees, its internal procedures see */
        int e;
        e = f77_me_new(m, f77_dtv_name[k], F77_ME_TYPE);
        if (e < 0) return;
        f77_me_ival[e] = f77_dtv[k];
    }
    k = 0;
    f77_uhn_pool[u][0] = 0;
    for (s = f77_scope_base; s < f77_nsym; s++) {
        int e;
        if (f77_sme[s] >= 0) {
            /* a procedure or generic the host has by USE: its internal
             * procedures have it too */
            e = f77_me_copy(m, f77_sname[s], f77_sme[s]);
            if (e < 0) return;
            continue;
        }
        if (!f77_sparam[s] && f77_hc_host == u && f77_hc_has(f77_sname[s]) && !f77_sexternal[s] && !f77_sintrinsic[s] &&
            !f77_slink[s] && f77_sname[s][0] != '%' &&
            (f77_shost[s] == 2 || (f77_sgidx[s] >= 0 && !f77_sarg[s]))) {
            /* a variable its internal procedures name: by its static
             * storage (VAR), or through the table (HVAR) */
            int q;
            e = f77_me_new(m, f77_sname[s], f77_shost[s] == 2 ? F77_ME_HVAR : F77_ME_VAR);
            if (e < 0) return;
            f77_me_ty[e] = f77_sty[s];
            f77_me_log[e] = f77_slog[s];
            f77_me_nar[e] = f77_snar[s];
            f77_me_ival[e] = f77_sty[s] == TY_CHAR ? f77_slen[s] : 0;
            f77_me_rrank[e] = f77_srank[s];
            f77_me_alloc[e] = (f77_salloc[s] ? 1 : f77_sptr[s] ? 2 : 0) | (f77_starg[s] ? 4 : 0) | (f77_sparr[s] ? 8 : 0);
            f77_me_pa[e] = f77_sparr[s] ? f77_sparr_at[s] : -1;
            f77_me_pan[e] = f77_sparr[s] && f77_sty[s] == TY_DERIVED ? f77_sparr_cnt[s] : -1;
            f77_me_vdt[e] = f77_sdt[s];
            f77_me_ashape[e] = f77_sashape[s];
            f77_me_lenslot[e] = -1;
            if (f77_shost[s] == 2) {
                int n;
                n = f77_hslot_of[s];
                f77_me_off[e] = n++;
                if (f77_sty[s] == TY_CHAR && f77_slen[s] < 0) f77_me_lenslot[e] = n++;
                for (q = 0; q < f77_srank[s]; q++) {
                    f77_me_lo[e][q] = f77_slov[s][q] >= 0 ? -(n++ + 1) : f77_slo[s][q];
                    f77_me_ext[e][q] = f77_sextv[s][q] >= 0 ? -(n++ + 1) : f77_sext[s][q];
                }
                if (f77_sassz[s]) f77_me_ext[e][f77_srank[s] - 1] = 0x7fffffff;      /* (*) */
            } else {
                f77_me_off[e] = f77_sgoff[s];
                f77_me_str[e] = ps_gname[f77_sgidx[s]];
                for (q = 0; q < f77_srank[s]; q++) { f77_me_lo[e][q] = f77_slo[s][q]; f77_me_ext[e][q] = f77_sext[s][q]; }
            }
            continue;
        }
        if (!f77_sparam[s]) {
            int n;
            n = (int)strlen(f77_sname[s]);
            if (k + n + 2 < 4096) { memcpy(f77_uhn_pool[u] + k, f77_sname[s], (size_t)n); k = k + n; f77_uhn_pool[u][k++] = ' '; f77_uhn_pool[u][k] = 0; }
            continue;
        }
        e = f77_me_new(m, f77_sname[s], F77_ME_PARAM);
        if (e < 0) return;
        f77_me_ty[e] = f77_sty[s];
        f77_me_log[e] = f77_slog[s];
        f77_me_ival[e] = f77_sty[s] == TY_CHAR ? f77_slen[s] : f77_spival[s];
        f77_me_d[e] = f77_spdval[s];
        f77_me_d2[e] = f77_spdval2[s];
        if (f77_sty[s] == TY_CHAR) {
            int q;
            q = f77_spstr[s];
            f77_me_str[e] = (char *)malloc((size_t)lex_str_len[q] + 1);
            memcpy(f77_me_str[e], lex_strpool + lex_str_off[q], (size_t)lex_str_len[q]);
            f77_me_str[e][lex_str_len[q]] = 0;
        }
    }
}
static void f77_hostnames_load(int h) {
    char *p;
    f77_hostnames_n = 0;
    p = f77_uhn_pool[h];
    while (*p) {
        int n;
        n = 0;
        while (p[n] && p[n] != ' ') n = n + 1;
        if (n > 0 && n < F77_MAX_NAME && f77_hostnames_n < F77_MAX_SYM) {
            memcpy(f77_hostnames[f77_hostnames_n], p, (size_t)n);
            f77_hostnames[f77_hostnames_n][n] = 0;
            f77_hostnames_n = f77_hostnames_n + 1;
        }
        p = p + n;
        while (*p == ' ') p = p + 1;
    }
}
/* At an internal procedure's end: an implicitly typed local named as a
 * host variable is host association, not supported yet. */
static void f77_hostnames_check(void) {
    int s;
    int k;
    for (s = f77_scope_base; s < f77_nsym; s++) {
        if (f77_styped[s] || f77_sarg[s] || f77_sparam[s] || f77_sexternal[s]) continue;
        if (s == f77_result_sym) continue;
        for (k = 0; k < f77_hostnames_n; k++) {
            if (strcmp(f77_hostnames[k], f77_sname[s]) == 0) {
                char m[160];
                sprintf(m, "%s: host association with a variable is not supported yet", f77_sname[s]);
                f77_error(m);
                break;
            }
        }
    }
}

/* --- USE and INTERFACE (Fortran 90) ------------------------------------ */

static char f77_mod_dir_buf[1024];

/* NAME.mod (lower case, as gfortran names it) from the current
 * directory: the table a compilation of the module left. */
static int f77_hexval(int ch) {
    if (ch >= '0' && ch <= '9') return ch - '0';
    if (ch >= 'a' && ch <= 'f') return ch - 'a' + 10;
    return -1;
}
static int f77_mod_read(char *nm) {
    char path[F77_MAX_NAME + 8];
    char *buf;
    char *p;
    int fd;
    int n;
    int cap;
    int m;
    int k;
    int hide_next;
    hide_next = 0;
    for (k = 0; nm[k]; k++) path[k] = (char)(nm[k] >= 'A' && nm[k] <= 'Z' ? nm[k] - 'A' + 'a' : nm[k]);
    strcpy(path + k, ".mod");
    fd = open(path, 0);
    if (fd < 0) return -1;
    /* the whole file, however long (a type's default image is a line) */
    cap = 1 << 16;
    buf = (char *)malloc((size_t)cap + 1);
    n = 0;
    for (;;) {
        int got;
        if (n == cap) { cap = cap * 2; buf = (char *)realloc(buf, (size_t)cap + 1); }
        got = (int)read(fd, buf + n, (size_t)(cap - n));
        if (got <= 0) break;
        n = n + got;
    }
    close(fd);
    buf[n] = 0;
    if (strncmp(buf, "F77MOD 7 ", 9) != 0) { free(buf); f77_error("this .mod file is not f77's"); return -2; }
    m = f77_mod_new(nm, -1);
    if (m < 0) { free(buf); return -2; }
    p = strchr(buf, '\n');
    while (p && *p) {
        char kind;
        char name[F77_MAX_NAME];
        int e;
        p = p + 1;
        if (!*p) break;
        kind = *p;
        e = -1;
        if (sscanf(p + 2, "%63s", name) != 1) break;
        if (kind == 'P') {
            int ty; int lg; int iv; int len;
            char d1[64]; char d2[64];
            char *q;
            e = f77_me_new(m, name, F77_ME_PARAM);
            if (e < 0) break;
            sscanf(p + 2, "%*s %d %d %d %63s %63s %d", &ty, &lg, &iv, d1, d2, &len);
            f77_me_ty[e] = ty; f77_me_log[e] = lg; f77_me_ival[e] = iv;
            f77_me_d[e] = strtod(d1, NULL); f77_me_d2[e] = strtod(d2, NULL);
            if (ty == TY_CHAR) {
                q = strchr(p, '|');
                f77_me_str[e] = (char *)malloc((size_t)len + 1);
                if (q) memcpy(f77_me_str[e], q + 1, (size_t)len);
                f77_me_str[e][len] = 0;
                p = q ? q + 1 + len : p;
            }
        } else if (kind == 'R') {
            int pk; int ty; int lg; int nr; int rr; int iv; int el; int na; int a;
            char link[F77_MAX_LINK];
            char *q;
            e = f77_me_new(m, name, F77_ME_PROC);
            if (e < 0) break;
            nr = 0;
            sscanf(p + 2, "%*s %255s %d %d %d %d %d %d %d %d", link, &pk, &ty, &lg, &nr, &rr, &iv, &el, &na);
            f77_me_str[e] = strdup(link);
            f77_me_pkind[e] = pk; f77_me_ty[e] = ty; f77_me_log[e] = lg; f77_me_nar[e] = nr; f77_me_rrank[e] = rr; f77_me_ival[e] = iv;
            f77_me_elem[e] = el;
            f77_me_nargs[e] = na;
            q = p + 2;
            for (a = 0; a < 10; a++) { while (*q && *q != ' ') q++; while (*q == ' ') q++; }
            for (a = 0; a < na && a < 16; a++) {
                f77_me_argty[e][a] = (int)strtol(q, &q, 10);
            }
            while (*q == ' ') q++;
            if (*q == '=') {
                char *eol;
                q++;
                while (*q == ' ') q++;
                eol = strchr(q, '\n');
                if (!eol) eol = q + strlen(q);
                f77_me_dnames[e] = (char *)malloc((size_t)(eol - q) + 1);
                memcpy(f77_me_dnames[e], q, (size_t)(eol - q));
                f77_me_dnames[e][eol - q] = 0;
            }
        } else if (kind == 'T') {
            /* a derived type: the one of its name and module this
             * compilation has, or a new one */
            char tm[F77_MAX_NAME];
            int dt; int sz; int al; int sq; int nc; int c; int k; int a;
            char *q;
            sscanf(p + 2, "%*s %63s %d %d %d %d", tm, &sz, &al, &sq, &nc);
            if (strcmp(tm, "-") == 0) tm[0] = 0;
            dt = f77_dt_lookup(name, tm);
            if (dt < 0) {
                if (f77_ndt >= F77_MAX_DT || f77_ndc + nc > F77_MAX_DTC) { f77_error("too many derived types"); break; }
                dt = f77_ndt++;
                strcpy(f77_dt_name[dt], name); strcpy(f77_dt_mod[dt], tm);
                f77_dt_size[dt] = sz; f77_dt_align[dt] = al; f77_dt_seq[dt] = sq; f77_dt_nc[dt] = nc;
                f77_dt_c0[dt] = f77_ndc; f77_dt_unit[dt] = -1;
                f77_dt_dfl[dt] = NULL; f77_dt_dflg[dt] = NULL;
                q = p + 2;
                for (a = 0; a < 6; a++) { while (*q && *q != ' ' && *q != '\n') q++; while (*q == ' ') q++; }
                for (k = 0; k < nc; k++) {
                    char cn[F77_MAX_NAME]; char rn[F77_MAX_NAME]; char rm[F77_MAX_NAME];
                    int used; int r;
                    c = f77_ndc++;
                    used = 0;
                    sscanf(q, "%63s %d %d %d %d %63s %63s %d %d %d%n", cn, &f77_dc_ty[c], &f77_dc_log[c], &f77_dc_nar[c],
                           &f77_dc_len[c], rn, rm, &f77_dc_off[c], &f77_dc_rank[c], &f77_dc_ptr[c], &used);
                    q = q + used;
                    strcpy(f77_dc_name[c], cn);
                    f77_dc_dt[c] = strcmp(rn, "-") == 0 ? -1 : f77_dt_lookup(rn, strcmp(rm, "-") == 0 ? "" : rm);
                    if (f77_dc_ty[c] == TY_DERIVED && f77_dc_dt[c] < 0) { f77_error("a .mod file's type of a component is not here"); break; }
                    for (r = 0; r < f77_dc_rank[c] && r < 7; r++) {
                        f77_dc_lo[c][r] = (int)strtol(q, &q, 10);
                        f77_dc_ext[c][r] = (int)strtol(q, &q, 10);
                    }
                    while (*q == ' ') q++;
                }
                if (k == nc && *q == '=') {
                    /* its default initialization: the image's bytes, those
                     * after the last written all zero */
                    f77_dt_dfl[dt] = (unsigned char *)calloc((size_t)(sz > 0 ? sz : 1), 1);
                    for (k = 0, q++; k < sz && f77_hexval(q[0]) >= 0 && f77_hexval(q[1]) >= 0; k++, q += 2)
                        f77_dt_dfl[dt][k] = (unsigned char)(f77_hexval(q[0]) * 16 + f77_hexval(q[1]));
                }
            }
        } else if (kind == 'A') {
            int pe; int q;
            char *qq;
            pe = f77_me_find(m, name);
            qq = p + 2 + strlen(name);
            for (q = 0; pe >= 0 && q < f77_me_nargs[pe] && q < 16; q++) {
                char tn[F77_MAX_NAME]; char tm[F77_MAX_NAME]; int used;
                used = 0;
                if (sscanf(qq, " %63s %63s%n", tn, tm, &used) != 2) break;
                qq = qq + used;
                f77_me_argdt[pe][q] = strcmp(tn, "-") == 0 ? -1 : f77_dt_lookup(tn, strcmp(tm, "-") == 0 ? "" : tm);
            }
        } else if (kind == 'W') {
            char tn[F77_MAX_NAME]; char tm[F77_MAX_NAME];
            int pe;
            sscanf(p + 2, "%*s %63s %63s", tn, tm);
            pe = f77_me_find(m, name);
            if (pe >= 0) f77_me_vdt[pe] = f77_dt_lookup(tn, strcmp(tm, "-") == 0 ? "" : tm);
        } else if (kind == 'D') {
            char tn[F77_MAX_NAME]; char tm[F77_MAX_NAME];
            int pe;
            sscanf(p + 2, "%*s %63s %63s", tn, tm);
            pe = f77_me_find(m, name);
            if (pe >= 0) f77_me_ival[pe] = f77_dt_lookup(tn, strcmp(tm, "-") == 0 ? "" : tm);
        } else if (kind == 'Y') {
            char tn[F77_MAX_NAME]; char tm[F77_MAX_NAME];
            sscanf(p + 2, "%*s %63s %63s", tn, tm);
            e = f77_me_new(m, name, F77_ME_TYPE);
            if (e < 0) break;
            f77_me_ival[e] = f77_dt_lookup(tn, strcmp(tm, "-") == 0 ? "" : tm);
            if (f77_me_ival[e] < 0) { f77_error("a .mod file's type is not here"); break; }
        } else if (kind == 'H') {
            hide_next = 1;                       /* the entity on the next line is PRIVATE */
        } else if (kind == 'V') {
            char blk[F77_MAX_LINK];
            char *q;
            int a; int k;
            e = f77_me_new(m, name, F77_ME_VAR);
            if (e < 0) break;
            sscanf(p + 2, "%*s %255s %d %d %d %d %d %d %d", blk, &f77_me_ty[e], &f77_me_log[e], &f77_me_nar[e],
                   &f77_me_ival[e], &f77_me_alloc[e], &f77_me_off[e], &f77_me_rrank[e]);
            f77_me_str[e] = strdup(blk);
            if (f77_me_rrank[e] < 0 || f77_me_rrank[e] > F77_MAX_RANK) f77_me_rrank[e] = 0;
            q = p + 2;
            for (a = 0; a < 9; a++) { while (*q && *q != ' ') q++; while (*q == ' ') q++; }
            for (k = 0; k < f77_me_rrank[e]; k++) {
                f77_me_lo[e][k] = (int)strtol(q, &q, 10);
                f77_me_ext[e][k] = (int)strtol(q, &q, 10);
            }
        } else if (kind == 'K') {
            int pe; int ne; int q; char *qq; int used;
            pe = f77_me_find(m, name);
            qq = p + 2 + strlen(name);
            ne = 0; used = 0;
            sscanf(qq, " %d%n", &ne, &used);
            qq = qq + used;
            if (pe >= 0) { f77_me_pa[pe] = f77_cxp_n; f77_me_pan[pe] = ne; }
            for (q = 0; q < ne; q++) {
                char d1[64]; char d2[64]; char hx[F77_MAX_STMT * 2 + 2]; int bo; int st; int sn; int sl; int at;
                used = 0;
                if (sscanf(qq, " %d %d %d %d %d %d %63s %63s %s%n", &f77_cx_ty, &f77_cx_i, &bo, &st, &sn, &sl, d1, d2, hx, &used) != 9) break;
                qq = qq + used;
                f77_cx_d = strtod(d1, NULL); f77_cx_d2 = strtod(d2, NULL); f77_cx_u = 0;
                if (f77_cx_ty == TY_CHAR) {
                    char buf[F77_MAX_STMT]; int b; unsigned int x;
                    for (b = 0; b < f77_cx_i && b < F77_MAX_STMT; b++) { sscanf(hx + 2 * b, "%2x", &x); buf[b] = (char)x; }
                    f77_cx_sidx = f77_intern_str(buf, b);
                }
                at = f77_cxp_push();
                f77_cxp[at].boff = bo; f77_cxp[at].sty = st; f77_cxp[at].snar = sn; f77_cxp[at].slen = sl;
            }
        } else if (kind == 'G') {
            char *q;
            char *eol;
            e = f77_me_new(m, name, F77_ME_GENERIC);
            if (e < 0) break;
            q = p + 2 + strlen(name);
            while (*q == ' ') q++;
            eol = strchr(q, '\n');
            if (!eol) eol = q + strlen(q);
            f77_me_str[e] = (char *)malloc((size_t)(eol - q) + 1);
            memcpy(f77_me_str[e], q, (size_t)(eol - q));
            f77_me_str[e][eol - q] = 0;
        }
        if (kind != 'H' && hide_next) { if (e >= 0) f77_me_private[e] = 1; hide_next = 0; }
        p = strchr(p, '\n');
    }
    free(buf);
    return m;
}

/* Every module of this file into its NAME.mod, after a clean compilation. */
static void f77_mod_write(void) {
    int m;
    for (m = 0; m < f77_nmod; m++) {
        char path[F77_MAX_NAME + 8];
        FILE *f;
        int k;
        int e;
        if (f77_mod_unit[m] < 0 || f77_mod_name[m][0] == '#' || f77_mod_name[m][0] == '@') continue;
        for (k = 0; f77_mod_name[m][k]; k++) {
            char c;
            c = f77_mod_name[m][k];
            path[k] = (char)(c >= 'A' && c <= 'Z' ? c - 'A' + 'a' : c);
        }
        strcpy(path + k, ".mod");
        f = fopen(path, "w");
        if (!f) { f77_error("cannot write a .mod file"); return; }
        fprintf(f, "F77MOD 7 %s\n", f77_mod_name[m]);
        {
            /* its derived types, each after those its components are of
             * (definition order), by name and defining module */
            int dt;
            for (dt = 0; dt < f77_ndt; dt++) {
                int used; int c;
                used = 0;
                for (e = 0; e < f77_nme; e++)
                    if (f77_me_mod[e] == m && f77_me_kind[e] == F77_ME_TYPE && f77_dt_reaches(f77_me_ival[e], dt)) used = 1;
                if (!used) continue;
                fprintf(f, "T %s %s %d %d %d %d", f77_dt_name[dt], f77_dt_mod[dt][0] ? f77_dt_mod[dt] : "-",
                        f77_dt_size[dt], f77_dt_align[dt], f77_dt_seq[dt], f77_dt_nc[dt]);
                for (c = f77_dt_c0[dt]; c < f77_dt_c0[dt] + f77_dt_nc[dt]; c++) {
                    int q;
                    fprintf(f, " %s %d %d %d %d %s %s %d %d %d", f77_dc_name[c], f77_dc_ty[c], f77_dc_log[c], f77_dc_nar[c],
                            f77_dc_len[c], f77_dc_dt[c] >= 0 ? f77_dt_name[f77_dc_dt[c]] : "-",
                            f77_dc_dt[c] >= 0 && f77_dt_mod[f77_dc_dt[c]][0] ? f77_dt_mod[f77_dc_dt[c]] : "-",
                            f77_dc_off[c], f77_dc_rank[c], f77_dc_ptr[c]);
                    for (q = 0; q < f77_dc_rank[c]; q++) fprintf(f, " %d %d", f77_dc_lo[c][q], f77_dc_ext[c][q]);
                }
                if (f77_dt_dfl[dt]) {
                    /* its default initialization (Fortran 95): = and the
                     * image in hexadecimal, as far as its last byte not 0 */
                    int k; int last;
                    last = f77_dt_size[dt];
                    while (last > 0 && f77_dt_dfl[dt][last - 1] == 0) last = last - 1;
                    fprintf(f, " =");
                    for (k = 0; k < last; k++) fprintf(f, "%02x", f77_dt_dfl[dt][k]);
                }
                fputc('\n', f);
            }
        }
        for (e = 0; e < f77_nme; e++) {
            if (f77_me_mod[e] != m) continue;
            if (f77_me_private[e]) fprintf(f, "H %s\n", f77_me_name[e]);    /* before the entity it hides */
            if (f77_me_kind[e] == F77_ME_PARAM) {
                fprintf(f, "P %s %d %d %d %a %a %d", f77_me_name[e], f77_me_ty[e], f77_me_log[e], f77_me_ival[e],
                        f77_me_d[e], f77_me_d2[e], f77_me_ty[e] == TY_CHAR ? f77_me_ival[e] : 0);
                if (f77_me_ty[e] == TY_CHAR) { fputc('|', f); fwrite(f77_me_str[e], 1, (size_t)f77_me_ival[e], f); }
                fputc('\n', f);
            } else if (f77_me_kind[e] == F77_ME_PROC) {
                int a;
                fprintf(f, "R %s %s %d %d %d %d %d %d %d %d", f77_me_name[e], f77_me_str[e], f77_me_pkind[e], f77_me_ty[e],
                        f77_me_log[e], f77_me_nar[e], f77_me_rrank[e], f77_me_ival[e], f77_me_elem[e], f77_me_nargs[e]);
                for (a = 0; a < f77_me_nargs[e] && a < 16; a++) fprintf(f, " %d", f77_me_argty[e][a]);
                if (f77_me_dnames[e]) fprintf(f, " = %s", f77_me_dnames[e]);
                fputc('\n', f);
                {
                    /* its dummies' derived types, by name and module */
                    int q; int any;
                    any = 0;
                    for (q = 0; q < f77_me_nargs[e] && q < 16; q++) if (f77_me_argdt[e][q] >= 0) any = 1;
                    if (any) {
                        fprintf(f, "A %s", f77_me_name[e]);
                        for (q = 0; q < f77_me_nargs[e] && q < 16; q++) {
                            int d;
                            d = f77_me_argdt[e][q];
                            if (d < 0) fprintf(f, " - -");
                            else fprintf(f, " %s %s", f77_dt_name[d], f77_dt_mod[d][0] ? f77_dt_mod[d] : "-");
                        }
                        fputc('\n', f);
                    }
                }
                if (f77_me_ty[e] == TY_DERIVED && f77_me_ival[e] >= 0)        /* its result's type */
                    fprintf(f, "D %s %s %s\n", f77_me_name[e], f77_dt_name[f77_me_ival[e]],
                            f77_dt_mod[f77_me_ival[e]][0] ? f77_dt_mod[f77_me_ival[e]] : "-");
            } else if (f77_me_kind[e] == F77_ME_TYPE) {
                int dt;
                dt = f77_me_ival[e];
                fprintf(f, "Y %s %s %s\n", f77_me_name[e], f77_dt_name[dt], f77_dt_mod[dt][0] ? f77_dt_mod[dt] : "-");
            } else if (f77_me_kind[e] == F77_ME_VAR) {
                int k;
                fprintf(f, "V %s %s %d %d %d %d %d %d %d", f77_me_name[e], f77_me_str[e], f77_me_ty[e], f77_me_log[e],
                        f77_me_nar[e], f77_me_ival[e], f77_me_alloc[e], f77_me_off[e], f77_me_rrank[e]);
                for (k = 0; k < f77_me_rrank[e]; k++) fprintf(f, " %d %d", f77_me_lo[e][k], f77_me_ext[e][k]);
                fputc('\n', f);
                if (f77_me_ty[e] == TY_DERIVED && f77_me_vdt[e] >= 0)        /* its type */
                    fprintf(f, "W %s %s %s\n", f77_me_name[e], f77_dt_name[f77_me_vdt[e]],
                            f77_dt_mod[f77_me_vdt[e]][0] ? f77_dt_mod[f77_me_vdt[e]] : "-");
                if (f77_me_pa[e] >= 0) {
                    /* a PARAMETER array's values: type, ival, dval, dval2,
                     * and a CHARACTER one's bytes in hex */
                    int ne; int q;
                    ne = 1;
                    for (k = 0; k < f77_me_rrank[e]; k++) ne = ne * f77_me_ext[e][k];
                    if (f77_me_ty[e] == TY_DERIVED) ne = f77_me_pan[e];
                    fprintf(f, "K %s %d", f77_me_name[e], ne);
                    for (q = 0; q < ne; q++) {
                        F77Cx *c; int b;
                        c = &f77_cxp[f77_me_pa[e] + q];
                        fprintf(f, " %d %d %d %d %d %d %a %a ", c->ty, c->i, c->boff, c->sty, c->snar, c->slen, c->d, c->d2);
                        if (c->ty == TY_CHAR) for (b = 0; b < c->i; b++) fprintf(f, "%02x", (unsigned char)lex_strpool[lex_str_off[c->sidx] + b]);
                        else fputc('-', f);
                    }
                    fputc('\n', f);
                }
            } else {
                fprintf(f, "G %s %s\n", f77_me_name[e], f77_me_str[e]);
            }
        }
        fclose(f);
    }
}

/* USE name [, rename-list] | USE name, ONLY: [only-list] (Fortran 90),
 * each item local => name, or name.  A module of this file compiled
 * before the USE, else NAME.mod. */
static void f77_stmt_use(int skip) {
    char mname[F77_MAX_NAME];
    int m;
    int only;
    int e;
    char loc[64][F77_MAX_NAME];
    char rem[64][F77_MAX_NAME];
    int nr;
    int k;
    if (!f77_decls_open) { f77_error("USE after the first executable statement"); return; }
    f77_scan_from(skip);
    if (lx_t == T_COMMA || lx_t == T_COLON) {
        f77_error("USE, INTRINSIC and USE :: are Fortran 2003, not supported");
        return;
    }
    if (lx_t != T_NAME) { f77_error("USE needs a module name"); return; }
    strcpy(mname, lex_name);
    f77_tok();
    m = f77_mod_find(mname);
    if (m < 0) m = f77_mod_read(mname);
    if (m == -2) return;
    if (m < 0) {
        char msg[160];
        sprintf(msg, "no module %s: neither in this file before the USE, nor a .mod file of it here", mname);
        f77_error(msg);
        return;
    }
    only = 0;
    nr = 0;
    if (lx_t == T_COMMA) {
        f77_tok();
        if (lx_t == T_NAME && strcmp(lex_name, "ONLY") == 0 && lx_rp < lx_rpe && *lx_rp == ':') {
            only = 1;
            f77_tok();
            f77_tok();                           /* : */
        }
        while (lx_t == T_NAME) {
            if (nr >= 64) { f77_error("too many names in a USE"); return; }
            if (f77_op_spec(loc[nr])) {
                /* OPERATOR(op) or ASSIGNMENT(=): never renamed in
                 * Fortran 90 */
                if (!only) { f77_error("an operator is named in a USE's ONLY list, not renamed"); return; }
                strcpy(rem[nr], loc[nr]);
                nr = nr + 1;
                if (lx_t != T_COMMA) break;
                f77_tok();
                continue;
            }
            strcpy(loc[nr], lex_name);
            strcpy(rem[nr], lex_name);
            f77_tok();
            if (lx_t == T_EQ || lx_t == T_ASSIGN) {
                /* => : the lexer's = then > */
                if (lx_t == T_ASSIGN) f77_tok();
                if (lx_t != T_GT && lx_t != T_GE) { f77_error("expected => in a USE"); return; }
                f77_tok();
                if (lx_t != T_NAME) { f77_error("expected a name after =>"); return; }
                strcpy(rem[nr], lex_name);
                f77_tok();
            } else if (!only) { f77_error("expected => in a USE rename"); return; }
            nr = nr + 1;
            if (lx_t != T_COMMA) break;
            f77_tok();
        }
    }
    if (lx_t != T_EOF) { f77_error("unexpected text in a USE"); return; }
    for (k = 0; k < nr; k++) {
        e = f77_me_find(m, rem[k]);
        if (e < 0 || f77_me_private[e]) {
            char msg[200];
            if (e < 0) sprintf(msg, "module %s has no %s", mname, f77_ent_disp(rem[k]));
            else sprintf(msg, "%s is PRIVATE in module %s", f77_ent_disp(rem[k]), mname);
            f77_error(msg);
            return;
        }
        f77_me_bind(e, loc[k]);
    }
    if (!only) {
        for (e = 0; e < f77_nme; e++) {
            int renamed;
            if (f77_me_mod[e] != m || f77_me_private[e]) continue;
            renamed = 0;
            for (k = 0; k < nr; k++) if (strcmp(rem[k], f77_me_name[e]) == 0) renamed = 1;
            if (!renamed) f77_me_bind(e, f77_me_name[e]);
        }
    }
}

/* INTERFACE (Fortran 90 12.3.2.1).  A generic name for module procedures
 * and interface bodies, INTERFACE name ... END INTERFACE, in a module; an
 * interface block of interface bodies, INTERFACE ... END INTERFACE, in
 * any unit; INTERFACE OPERATOR(op) and ASSIGNMENT(=) the generics
 * "OP:op" and "ASG:" (f77_op_spec).  f77_iface_open is the generic being
 * read, -2 an unnamed block, -1 none. */
static int f77_iface_open = -1;
/* An interface body being read (f77_ib_in): its declarations go through
 * the ordinary declaration code in a scope of their own, its dummies
 * bound to nothing; at its END what a caller needs is taken from them --
 * a procedure entity like a module procedure's (f77_ib_end) -- and the
 * scope dropped. */
static int f77_ib_base; static int f77_ib_frame; static int f77_ib_scope;
static int f77_ib_kind; static int f77_ib_elem; static int f77_ib_rty; static int f77_ib_rlog; static int f77_ib_rlen;
static char f77_ib_kname[F77_MAX_NAME];       /* its header's kind, when that is a name */
static char f77_ib_name[F77_MAX_NAME];
static char f77_ib_rname[F77_MAX_NAME];
static char f77_ib_tname[F77_MAX_NAME];
static char f77_ib_dn[16][F77_MAX_NAME];
static int f77_ib_nd;
static int f77_ib_imap[26]; static int f77_ib_ilen[26]; static int f77_ib_ilog[26]; static int f77_ib_inar[26];
static int f77_ib_inone; static int f77_ib_isaid; static int f77_ib_iset;
static int f77_ib_tab = -1;                   /* this unit's interface bodies' table ("@u") */
static int f77_ib_tab_unit = -1;

static void f77_ib_begin(void) {
    int c; int skip; int ty;
    f77_ib_in = 1;
    f77_ib_base = f77_nsym;
    f77_ib_scope = f77_scope_base;
    f77_ib_frame = f77_frame;
    f77_scope_base = f77_nsym;
    /* no host association in an interface body (F90 12.3.2.1): the
     * default implicit typing, unless it says otherwise */
    memcpy(f77_ib_imap, f77_imp_map, sizeof f77_ib_imap); memcpy(f77_ib_ilen, f77_imp_len, sizeof f77_ib_ilen);
    memcpy(f77_ib_ilog, f77_imp_log, sizeof f77_ib_ilog); memcpy(f77_ib_inar, f77_imp_nar, sizeof f77_ib_inar);
    f77_ib_inone = f77_imp_none; f77_ib_isaid = f77_imp_said; f77_ib_iset = f77_imp_set;
    for (c = 0; c < 26; c++) {
        f77_imp_map[c] = (c >= 'I' - 'A' && c <= 'N' - 'A') ? TY_INT : TY_FLOAT;
        f77_imp_len[c] = 1; f77_imp_log[c] = 0; f77_imp_nar[c] = 0;
    }
    f77_imp_none = 0; f77_imp_said = 0; f77_imp_set = 0;
    ty = f77_unit_header_ty();
    f77_ib_kind = ty >= 0 ? F77_UNIT_FUNC : F77_UNIT_SUBR;
    f77_ib_elem = lx_stmt_elemental;
    skip = ty >= 0 ? f77_function_skip() : 10;
    f77_ib_rty = ty >= 0 && !f77_starts("FUNCTION") ? ty : -1;
    f77_ib_rlog = f77_hdr_log;
    f77_ib_rlen = ty == TY_CHAR ? f77_hdr_clen : 1;
    if (ty == TY_CHAR && f77_hdr_clen == -2) f77_ib_rlen = f77_hdr_char_len();
    f77_ib_kname[0] = 0;
    if (ty >= 0 && f77_hdr_kind_off >= 0 && !f77_hdr_kind_name(f77_ib_kname)) {
        f77_ib_kname[0] = 0;
        f77_scan_from(f77_hdr_kind_off);
        f77_ib_rty = f77_kind_sel(ty);
        if (f77_ib_rty < 0) f77_ib_rty = ty;
    }
    strcpy(f77_ib_rname, lx_stmt_result);
    if (ty == TY_DERIVED) strcpy(f77_ib_tname, f77_hdr_tname);
    f77_scan_from(skip);
    if (lx_t != T_NAME) { f77_error("an interface body needs a name"); return; }
    strcpy(f77_ib_name, lex_name);
    if (!f77_ib_rname[0]) strcpy(f77_ib_rname, lex_name);
    f77_tok();
    f77_hdr_skip_len();
    f77_ib_nd = 0;
    if (lx_t == T_LP) {
        f77_tok();
        while (lx_t == T_NAME) {
            int d;
            if (f77_ib_nd >= 16) { f77_error("too many dummy arguments in an interface body"); return; }
            strcpy(f77_ib_dn[f77_ib_nd++], lex_name);
            d = f77_sym(lex_name);
            f77_sarg[d] = 1;
            f77_sval[d] = f77_iconst(0);         /* nothing: only its type and shape are read */
            f77_tok();
            if (lx_t != T_COMMA) break;
            f77_tok();
        }
        if (lx_t == T_STAR) { f77_error("an alternate return in an interface body is not supported"); return; }
        if (lx_t == T_RP) f77_tok();
    }
    lx_t = T_EOF;
}

/* The table of this unit's interface bodies, and of its generics when it
 * is no module ("@u"). */
static int f77_ib_table(void) {
    if (f77_ib_tab < 0 || f77_ib_tab_unit != f77_cur_unit) {
        char key[24];
        sprintf(key, "@%d", f77_cur_unit);
        f77_ib_tab = f77_mod_find(key);
        if (f77_ib_tab < 0) f77_ib_tab = f77_mod_new(key, f77_cur_unit);
        f77_ib_tab_unit = f77_cur_unit;
    }
    return f77_ib_tab;
}

static void f77_ib_end(void) {
    int e; int k; int rs;
    e = f77_me_new(f77_ib_table(), f77_ib_name, F77_ME_PROC);
    if (e < 0) return;
    f77_me_iface[e] = 1;
    f77_me_str[e] = strdup(f77_ib_name);             /* an external's link name */
    f77_me_pkind[e] = f77_ib_kind;
    f77_me_elem[e] = f77_ib_elem;
    f77_me_nargs[e] = f77_ib_nd;
    for (k = 0; k < f77_ib_nd; k++) {
        int d; int l; char *o;
        d = f77_sym_find(f77_ib_dn[k]);
        f77_me_argty[e][k] = f77_sym_argty(d);
        if (f77_sty[d] == TY_DERIVED) f77_me_argdt[e][k] = f77_sdt[d];
        o = f77_me_dnames[e];
        l = o ? (int)strlen(o) : 0;
        f77_me_dnames[e] = (char *)realloc(o, (size_t)l + strlen(f77_ib_dn[k]) + 2);
        if (l) f77_me_dnames[e][l++] = ' ';
        strcpy(f77_me_dnames[e] + l, f77_ib_dn[k]);
    }
    if (f77_ib_kind == F77_UNIT_FUNC) {
        /* the result: the header's type, or its variable's declaration,
         * or its letter's */
        rs = f77_sym(f77_ib_rname);
        if (f77_ib_rty >= 0 && f77_ib_kname[0]) {
            /* REAL(WP) FUNCTION, WP from the body's USE */
            int kt;
            kt = f77_kind_named(f77_ib_rty, f77_ib_kname, 1);
            if (kt >= 0) f77_ib_rty = kt;
        }
        f77_me_ty[e] = f77_ib_rty >= 0 ? f77_ib_rty : f77_sty[rs];
        f77_me_log[e] = f77_ib_rty >= 0 ? f77_ib_rlog : f77_slog[rs];
        f77_me_rrank[e] = f77_srank[rs];
        f77_me_ival[e] = f77_me_ty[e] == TY_CHAR ? (f77_ib_rty >= 0 ? f77_ib_rlen : f77_slen[rs]) : 0;
        if (f77_me_ty[e] == TY_DERIVED) f77_me_ival[e] = f77_ib_rty >= 0 ? f77_dt_find(f77_ib_tname) : f77_sdt[rs];
        if (f77_me_ty[e] == TY_CHAR && f77_me_ival[e] < 0) f77_error("an interface body of assumed CHARACTER length is not supported");
        if (f77_snar[rs]) f77_error("an INTEGER*2 or LOGICAL*1 FUNCTION's interface body is not supported");
    } else f77_me_ty[e] = TY_INT;
    /* the scope dropped, the unit's own back */
    f77_nsym = f77_ib_base;
    f77_scope_base = f77_ib_scope;
    f77_frame = f77_ib_frame;
    memcpy(f77_imp_map, f77_ib_imap, sizeof f77_ib_imap); memcpy(f77_imp_len, f77_ib_ilen, sizeof f77_ib_ilen);
    memcpy(f77_imp_log, f77_ib_ilog, sizeof f77_ib_ilog); memcpy(f77_imp_nar, f77_ib_inar, sizeof f77_ib_inar);
    f77_imp_none = f77_ib_inone; f77_imp_said = f77_ib_isaid; f77_imp_set = f77_ib_iset;
    f77_ib_in = 0;
    if (f77_sym_find(f77_ib_name) >= 0) {
        char m[F77_MAX_NAME + 60];
        sprintf(m, "%s has an interface body: it is not declared again", f77_ib_name);
        f77_error(m);
        return;
    }
    f77_me_bind(e, f77_ib_name);
    if (f77_iface_open >= 0) {
        char *sp;
        sp = f77_gi_spec[f77_iface_open];
        if (strlen(sp) + strlen(f77_ib_name) + 2 >= 512) { f77_error("too many procedures in a generic"); return; }
        if (sp[0]) strcat(sp, " ");
        strcat(sp, f77_ib_name);
    }
}

/* OPERATOR(op) or ASSIGNMENT(=), the current token its first name: the
 * generic's internal name in out ("OP:op", "ASG:") and 1, the tokens
 * taken; 0, nothing taken, when it is neither. */
static int f77_op_spec(char *out) {
    int t;
    if (lx_t != T_NAME || lx_rp >= lx_rpe || *lx_rp != '(') return 0;
    if (strcmp(lex_name, "ASSIGNMENT") == 0) {
        f77_tok(); f77_tok();
        if (lx_t != T_ASSIGN) { f77_error("ASSIGNMENT(=) is the only assignment"); strcpy(out, "ASG:"); return 1; }
        f77_tok();
        if (lx_t != T_RP) f77_error("expected ) after ASSIGNMENT(=");
        else f77_tok();
        strcpy(out, "ASG:");
        return 1;
    }
    if (strcmp(lex_name, "OPERATOR") != 0) return 0;
    f77_tok(); f77_tok();
    t = lx_t;
    if (t == T_DOTOP) {
        /* and no longer: the name goes into a symbol's, which it overran */
        if (strlen(lex_name) > 31) { f77_error("a defined operator's name is 31 letters at most"); strcpy(out, "OP:?"); return 1; }
        sprintf(out, "OP:.%s.", lex_name);
    } else if (t >= T_PLUS && t <= T_NEQV && t != T_COLON) sprintf(out, "OP:%s", f77_op_name(t));
    else { f77_error("expected an operator in OPERATOR( )"); strcpy(out, "OP:?"); return 1; }
    f77_tok();
    if (lx_t != T_RP) f77_error("expected ) after OPERATOR(op");
    else f77_tok();
    return 1;
}

static void f77_stmt_interface(void) {
    char nm[F77_MAX_NAME];
    int g;
    f77_scan_from(9);
    if (lx_t == T_EOF) { f77_iface_open = -2; return; }        /* a block of interface bodies */
    if (lx_t != T_NAME) { f77_error("expected a name after INTERFACE"); return; }
    if (!f77_op_spec(nm)) { strcpy(nm, lex_name); f77_tok(); }
    /* a second block of one generic extends it (F90 14.1.2.3) */
    for (g = 0; g < f77_gi_n; g++) if (strcmp(f77_gi_name[g], nm) == 0) { f77_iface_open = g; return; }
    if (f77_gi_n >= 32) { f77_error("too many generic interfaces"); return; }
    strcpy(f77_gi_name[f77_gi_n], nm);
    f77_gi_spec[f77_gi_n][0] = 0;
    f77_iface_open = f77_gi_n;
    f77_gi_n = f77_gi_n + 1;
}
/* A statement inside an INTERFACE block: 1 when it was one (0: a
 * declaration of an interface body, for the ordinary code). */
static int f77_iface_stmt(void) {
    int n;
    if (f77_iface_open == -1) return 0;
    if (f77_ib_in) {
        if (f77_is_unit_end()) { f77_ib_end(); lx_t = T_EOF; return 1; }
        if (!f77_stmt_is_declaration(f77_classify()) || f77_unit_header_ty() >= 0 || f77_starts("SUBROUTINE")) {
            f77_error("an interface body holds declarations only");
            lx_t = T_EOF;
            return 1;
        }
        return 0;
    }
    if (lx_stmt_len >= 12 && strncmp(lx_stmt, "ENDINTERFACE", 12) == 0) {
        f77_scan_from(12);
        if (lx_t == T_NAME) {
            char nm[F77_MAX_NAME];
            if (!f77_op_spec(nm)) { strcpy(nm, lex_name); f77_tok(); }
            if (f77_iface_open < 0 || strcmp(nm, f77_gi_name[f77_iface_open]) != 0) f77_error("END INTERFACE names another interface");
        }
        if (f77_iface_open >= 0 && f77_gi_spec[f77_iface_open][0] == 0) f77_error("a generic interface with no procedure");
        if (f77_iface_open >= 0) {
            /* its interface bodies all FUNCTIONs or all SUBROUTINEs
             * (F90 14.1.2.3) */
            char *p; int kind;
            kind = 0;
            p = f77_gi_spec[f77_iface_open];
            while (*p) {
                char nm[F77_MAX_NAME]; int k; int e;
                k = 0;
                while (*p && *p != ' ' && k < F77_MAX_NAME - 1) nm[k++] = *p++;
                nm[k] = 0;
                while (*p == ' ') p++;
                e = f77_ib_tab >= 0 && f77_ib_tab_unit == f77_cur_unit ? f77_me_find(f77_ib_tab, nm) : -1;
                if (e < 0) continue;
                if (kind && f77_me_pkind[e] != kind) { f77_error("a generic's procedures are all FUNCTIONs or all SUBROUTINEs"); break; }
                kind = f77_me_pkind[e];
            }
        }
        if (f77_iface_open >= 0 && f77_ukind[f77_cur_unit] != F77_UNIT_MODULE) {
            /* a generic of a unit that is no module: its own, now, its
             * specifics the interface bodies of its table */
            int e; int g;
            g = f77_iface_open;
            e = f77_me_find(f77_ib_table(), f77_gi_name[g]);
            if (e >= 0 && f77_me_kind[e] == F77_ME_GENERIC) {
                /* a second block of one generic: its specifics added */
                char *o; size_t l;
                o = f77_me_str[e];
                l = strlen(o);
                f77_me_str[e] = (char *)realloc(o, l + strlen(f77_gi_spec[g]) + 2);
                if (l) f77_me_str[e][l++] = ' ';
                strcpy(f77_me_str[e] + l, f77_gi_spec[g]);
                e = -1;
            } else e = f77_me_new(f77_ib_table(), f77_gi_name[g], F77_ME_GENERIC);
            if (e >= 0) {
                f77_me_str[e] = strdup(f77_gi_spec[g]);
                if (f77_sym_find(f77_gi_name[g]) >= 0) {
                    char m[F77_MAX_NAME + 60];
                    sprintf(m, "%s, a generic name, is declared otherwise too", f77_ent_disp(f77_gi_name[g]));
                    f77_error(m);
                } else f77_me_bind(e, f77_gi_name[g]);
            }
            f77_gi_n = g;                        /* not a module's, for a snapshot */
        }
        f77_iface_open = -1;
        return 1;
    }
    if (f77_unit_header_ty() >= 0 || f77_starts("SUBROUTINE")) { f77_ib_begin(); return 1; }
    if ((n = f77_starts("MODULEPROCEDURE")) != 0) {
        if (f77_iface_open < 0) { f77_error("MODULE PROCEDURE is a generic interface's"); lx_t = T_EOF; return 1; }
        if (f77_ukind[f77_cur_unit] != F77_UNIT_MODULE) {
            f77_error("MODULE PROCEDURE is in a module's generic interface (F90 12.3.2.1)");
            lx_t = T_EOF;
            return 1;
        }
        f77_scan_from(n);
        while (lx_t == T_NAME) {
            char *sp;
            sp = f77_gi_spec[f77_iface_open];
            if (strlen(sp) + strlen(lex_name) + 2 >= 512) { f77_error("too many procedures in a generic"); return 1; }
            if (sp[0]) strcat(sp, " ");
            strcat(sp, lex_name);
            f77_tok();
            if (lx_t != T_COMMA) break;
            f77_tok();
        }
        return 1;
    }
    f77_error("an INTERFACE block holds interface bodies and MODULE PROCEDURE statements");
    lx_t = T_EOF;
    return 1;
}

/* A reference to the generic of module entity g with these actuals'
 * types (f77_act_tys): the specific whose dummies match, by the entity
 * of its module; -1, reported, when none does. */
static int f77_generic_pick(int g, int *tys, int n) {
    char *p;
    int m;
    m = f77_me_home[g];
    p = f77_me_str[g];
    while (*p) {
        char nm[F77_MAX_NAME];
        int e;
        e = f77_gen_item(&p, m, nm);
        if (e >= 0 && f77_me_kind[e] == F77_ME_PROC && f77_me_nargs[e] >= n) {
            int a;
            /* by type and rank (F90 14.1.2.3; kinds are types here); the
             * dummies past the actuals OPTIONAL */
            for (a = 0; a < n && a < 16; a++) {
                if ((f77_me_argty[e][a] & 255) != (tys[a] & 255) || ((f77_me_argty[e][a] >> 12) & 15) != ((tys[a] >> 12) & 15)) break;
                if ((tys[a] & 15) == TY_DERIVED && f77_gp_dts && f77_gp_dts[a] != f77_me_argdt[e][a]) break;     /* and the derived type */
            }
            if (a == n || a == 16) {
                for (a = n; a < f77_me_nargs[e] && a < 16; a++) if (!(f77_me_argty[e][a] & F77_ARG_OPT)) break;
                if (a >= f77_me_nargs[e] || a == 16) return e;
            }
        }
    }
    {
        char msg[160];
        sprintf(msg, "no procedure of the generic %s takes these arguments", f77_me_name[g]);
        f77_error(msg);
    }
    return -1;
}

/* Record the unit's name from its header statement. */
static void f77_unit_name(int u) {
    int skip;
    if (f77_starts("SUBROUTINE")) skip = 10;
    else skip = f77_function_skip();
    f77_scan_from(skip);
    if (lx_t == T_NAME) strcpy(f77_uname[u], lex_name);
    else { f77_error("subprogram needs a name"); strcpy(f77_uname[u], "unnamed"); }
}

/* Resolve where `n` incoming arguments arrive.  Without this the
 * codegen's entry sequence is skipped entirely (it gates on h_val <
 * hl_param_nflat) and the argument registers are never moved into the
 * registers the allocator chose -- which silently "works" only when
 * the allocator happens to pick the ABI register.  Every Fortran
 * argument is one 32-bit word (an address, or a hidden CHARACTER
 * length), so every tag is 0.  Called again from f77_layout_static
 * when the declarations turn out to add hidden lengths: a later
 * argument never moves an earlier one, so re-running is safe. */
static void f77_assign_params(int n) {
    int i;
    int ord;
    hl_param_room(n);    /* the tables grow (hir.h); their tags all 0 */
    hl_param_nflat = n;
    hl_nparams = n;
    hi_abi_assign(hl_param_tags, hl_param_nflat, hl_param_map);
    ord = 0;
    i = 0;
    while (i < hl_param_nflat) {
        if (hl_param_map[i] < 0) { hl_param_stkord[i] = ord; ord = ord + 4; }
        else hl_param_stkord[i] = -1;
        i = i + 1;
    }
}

/* Bind this unit's header: record its dummy arguments as by-reference
 * symbols backed by HIR PARAMs, and, for a FUNCTION, create the result
 * variable that shares the unit's name. */
static void f77_bind_unit(int u) {
    int skip;
    int s;
    int nparam;
    int rty;

    f77_cur_unit = u;
    f77_result_sym = -1;
    f77_result_desc = -1;
    f77_htab = -1;
    f77_ndtv = 0;
    f77_dtt_n = 0;
    f77_dtt_used = 0;
    f77_td_in = 0;
    nparam = 0;
    f77_unit_nparams = 0;
    f77_ci_n = 0;
    f77_decls_open = 1;
    f77_cm_n = 0;
    f77_save_all = 0;
    f77_sv_n = 0;
    f77_di_n = 0;
    f77_ldro_n = 0;
    f77_stf_n = 0;
    f77_stf_pool_n = 0;
    f77_stfb_n = 0;
    f77_eq_n = 0;

    /* Reset the implicit-typing map to the default rule. */
    {
        int c;
        for (c = 0; c < 26; c++) {
            f77_imp_map[c] = (c >= 'I' - 'A' && c <= 'N' - 'A') ? TY_INT : TY_FLOAT;
            f77_imp_len[c] = 1;
            f77_imp_log[c] = 0;
            f77_imp_nar[c] = 0;
        }
    }
    f77_imp_ready = 1;
    f77_imp_none = 0;
    f77_imp_said = 0;
    f77_imp_set = 0;
    f77_imp_late = 0;
    f77_hostnames_n = 0;
    if (f77_uhost[u] >= 0) {
        /* a hosted procedure (Fortran 90): its host's implicit typing,
         * and what host association gives it -- a module's entities, an
         * internal procedure its host's PARAMETERs (and the names of the
         * host's variables, which it may not use yet) */
        int h;
        int m;
        h = f77_uhost[u];
        memcpy(f77_imp_map, f77_uimp_map[h], sizeof(f77_imp_map));
        memcpy(f77_imp_len, f77_uimp_len[h], sizeof(f77_imp_len));
        memcpy(f77_imp_log, f77_uimp_log[h], sizeof(f77_imp_log));
        memcpy(f77_imp_nar, f77_uimp_nar[h], sizeof(f77_imp_nar));
        f77_imp_none = f77_uimp_none[h];
        m = f77_mod_find(f77_ukind[h] == F77_UNIT_MODULE ? f77_uname[h] : f77_host_key(h));
        if (m >= 0) f77_mod_bind_all(m);
        if (f77_ukind[h] != F77_UNIT_MODULE) f77_hostnames_load(h);
    }

    if (f77_ukind[u] == F77_UNIT_PROGRAM || f77_ukind[u] == F77_UNIT_BDATA || f77_ukind[u] == F77_UNIT_MODULE) {
        hl_param_nflat = 0;
        hl_nparams = 0;
        return;
    }

    /* Skip past the keyword and the unit name to the argument list. */
    skip = 0;
    if (f77_uentry_parent[u] >= 0) skip = 5;                   /* ENTRY */
    else if (f77_ukind[u] == F77_UNIT_SUBR) skip = 10;         /* SUBROUTINE */
    else {
        rty = f77_unit_header_ty();
        skip = f77_function_skip();
        (void)rty;
        if (f77_hdr_kind_off >= 0 && f77_urpend[u] && !f77_ukname[u][0]) {
            /* REAL(expression) FUNCTION, not for the scan to tell: this
             * scope's names tell it now, or it is refused */
            int kt;
            f77_scan_from(f77_hdr_kind_off);
            kt = f77_kind_sel(f77_urty[u]);
            if (kt >= 0) f77_urty[u] = kt;
            f77_urpend[u] = 0;
        }
        if (f77_urty[u] == TY_CHAR && f77_urlen[u] == F77_LEN_PEND && f77_hdr_clen == -2 && !f77_ultext[u][0]) {
            /* CHARACTER(LEN=expression) FUNCTION likewise */
            f77_urlen[u] = f77_hdr_char_len();
        }
    }
    f77_scan_from(skip);
    if (lx_t != T_NAME) { f77_error("subprogram needs a name"); return; }
    f77_tok();
    f77_hdr_skip_len();

    /* A CHARACTER FUNCTION takes its result buffer and length as two
     * hidden leading arguments; the dummies follow. */
    if (f77_ukind[u] == F77_UNIT_FUNC && f77_urty[u] == TY_CHAR) nparam = 2;
    if (f77_ukind[u] == F77_UNIT_FUNC && (f77_urty[u] == TY_DCPLX || f77_urty[u] == TY_DERIVED)) nparam = 1;
    if (f77_ukind[u] == F77_UNIT_FUNC &&
        (f77_urrank[u] > 0 || (f77_uentry_parent[u] >= 0 && f77_urrank[f77_uentry_parent[u]] > 0))) {
        int e;
        int ent;
        ent = f77_uentry_parent[u] >= 0;
        for (e = 0; e < f77_nunit; e++) if (f77_uentry_parent[e] == u) ent = 1;
        if (f77_urty[u] == TY_CHAR && f77_urlen[u] < 0) {
            f77_error(f77_urlen[u] == F77_LEN_PEND
                      ? "an array-valued CHARACTER FUNCTION's length must be known where its header is"
                      : "an array-valued FUNCTION of assumed CHARACTER length is not supported");
            return;
        }
        if (f77_urnar[u]) { f77_error("an INTEGER*2 or LOGICAL*1 array-valued FUNCTION is not supported yet"); return; }
        if (ent) { f77_error("ENTRY in an array-valued FUNCTION is not supported"); return; }
        nparam = 1;                              /* the caller's descriptor */
    }

    if (lx_t == T_LP) {
        f77_tok();
        if (lx_t != T_RP) {
            for (;;) {
                if (lx_t == T_STAR) {
                    /* alternate return: no argument travels for it */
                    f77_tok();
                    if (lx_t != T_COMMA) break;
                    f77_tok();
                    continue;
                }
                if (lx_t != T_NAME) { f77_error("bad dummy argument"); break; }
                f77_hide_assoc(lex_name);
                s = f77_sym_param(lex_name, nparam);
                if (f77_ci_n < F77_MAX_COPYIN) {
                    f77_ci_sym[f77_ci_n] = s;
                    f77_ci_addr[f77_ci_n] = f77_sval[s];
                    f77_ci_n = f77_ci_n + 1;
                }
                nparam = nparam + 1;
                f77_tok();
                if (lx_t != T_COMMA) break;
                f77_tok();
            }
        }
        if (lx_t == T_RP) f77_tok();
    }

    /* an internal procedure: its host's table, the hidden last argument
     * (f77_host_extra), and the host variables reached through it */
    if (f77_uhost[u] >= 0 && f77_ukind[f77_uhost[u]] != F77_UNIT_MODULE && f77_uentry_parent[u] < 0) {
        int hm;
        f77_htab = hi_emit(HI_PARAM, HL_ADDR_TY, -1, -1, nparam, NULL);
        nparam = nparam + 1;
        hm = f77_mod_find(f77_host_key(f77_uhost[u]));
        if (hm >= 0) f77_bind_hvars(hm);
    }

    f77_unit_nparams = nparam;
    f77_assign_params(nparam);

    if (f77_ukind[u] == F77_UNIT_FUNC && f77_urrank[u] > 0) {
        /* an array: a local of the declared shape, the caller's
         * descriptor hidden param 0 (f77_afn_copyout) */
        f77_result_desc = hi_emit(HI_PARAM, HL_ADDR_TY, -1, -1, 0, NULL);
        f77_hide_assoc(f77_unit_rname(u));
        f77_result_sym = f77_sym(f77_unit_rname(u));
        f77_sty[f77_result_sym] = f77_urty[u];
        f77_slog[f77_result_sym] = f77_urlog[u];
        if (f77_urty[u] == TY_CHAR) f77_slen[f77_result_sym] = f77_urlen[u];
        f77_styped[f77_result_sym] = (skip != 8 && skip != 5) ? 1 : 0;
        f77_realloc_sym(f77_result_sym);
    } else if (f77_ukind[u] == F77_UNIT_FUNC && f77_urty[u] == TY_CHAR) {
        /* The result is the caller's buffer: a by-reference CHARACTER
         * dummy in all but name, with its length in hidden param 1. */
        f77_hide_assoc(f77_unit_rname(u));
        f77_result_sym = f77_sym_param(f77_unit_rname(u), 0);
        f77_sty[f77_result_sym] = TY_CHAR;
        f77_styped[f77_result_sym] = 1;
        /* a length still to be told (F77_LEN_PEND): the caller's, until
         * the declarations tell it (f77_emit_copyin) */
        f77_slen[f77_result_sym] = f77_urlen[u] < 0 ? -1 : f77_urlen[u];
        f77_slenv[f77_result_sym] = hi_emit(HI_PARAM, TY_INT, -1, -1, 1, NULL);
    } else if (f77_ukind[u] == F77_UNIT_FUNC && f77_urty[u] == TY_DERIVED) {
        /* a structure: in the caller's temporary, hidden param 0
         * (f77_dt_fcall), its type known once the unit's declarations
         * and USEs are (f77_emit_copyin) */
        f77_hide_assoc(f77_unit_rname(u));
        f77_result_sym = f77_sym_param(f77_unit_rname(u), 0);
        f77_sty[f77_result_sym] = TY_DERIVED;
        f77_sdt[f77_result_sym] = f77_dt_find(f77_urtn[u]);
        f77_styped[f77_result_sym] = 1;
    } else if (f77_ukind[u] == F77_UNIT_FUNC && f77_urty[u] == TY_DCPLX) {
        /* The result is the caller's 16-byte temporary, hidden param 0
         * (f77_dcx_fcall): a by-reference COMPLEX*16 dummy in all but name. */
        f77_hide_assoc(f77_unit_rname(u));
        f77_result_sym = f77_sym_param(f77_unit_rname(u), 0);
        f77_sty[f77_result_sym] = TY_DCPLX;
        f77_styped[f77_result_sym] = 1;
    } else if (f77_ukind[u] == F77_UNIT_FUNC) {
        f77_hide_assoc(f77_unit_rname(u));
        f77_result_sym = f77_sym(f77_unit_rname(u));
        f77_sty[f77_result_sym] = f77_urty[u];
        f77_slog[f77_result_sym] = f77_urlog[u];
        f77_snar[f77_result_sym] = f77_urnar[u];
        /* A typed header (INTEGER FUNCTION F...) is an explicit
         * declaration; a bare FUNCTION F relies on implicit typing,
         * which a later IMPLICIT may not change (phase 1 already told
         * every caller the result type). */
        f77_styped[f77_result_sym] = (skip != 8 && skip != 5) ? 1 : 0;
        f77_realloc_sym(f77_result_sym);
    }

    /* a typed header (INTEGER FUNCTION F) is the result's one type statement */
    if (f77_result_sym >= 0 && skip != 8 && skip != 5) f77_sdeclared[f77_result_sym] = 1;

    /* Phantoms for the family's other dummies (see f77_famd_name). */
    if (f77_ukind[u] != F77_UNIT_PROGRAM && f77_ukind[u] != F77_UNIT_BDATA) {
        int fam;
        int q;
        fam = f77_uentry_parent[u] >= 0 ? f77_uentry_parent[u] : u;
        for (q = 0; q < f77_nfamd; q++) {
            int du;
            int ps;
            du = f77_famd_unit[q];
            if (du == u || du < 0) continue;        /* du < 0: an ENTRY the scan gave no unit (an error's) */
            if (du != fam && f77_uentry_parent[du] != fam) continue;
            ps = f77_sym_find(f77_famd_name[q]);
            if (ps >= 0) continue;                    /* a real dummy of this unit, or seen */
            ps = f77_sym(f77_famd_name[q]);           /* a frame slot ... */
            f77_sarg[ps] = 1;                         /* ... treated as the address passed */
        }
    }

    /* Entry names and the function name denote one result (F77 15.7.3). */
    if (f77_ukind[u] == F77_UNIT_FUNC && f77_result_sym >= 0) {
        int fam;
        int e;
        fam = f77_uentry_parent[u] >= 0 ? f77_uentry_parent[u] : u;
        for (e = 0; e < f77_nunit; e++) {
            if (e == u) continue;
            if (e != fam && f77_uentry_parent[e] != fam) continue;
            /* A COMPLEX*16 result lives in the caller's temporary, any
             * other in this frame: one family cannot have both. */
            if ((f77_urty[e] == TY_DCPLX) != (f77_urty[u] == TY_DCPLX)) {
                f77_error("an ENTRY of a different type than its COMPLEX*16 FUNCTION (or the reverse) is not supported");
                return;
            }
            /* One of another type shares the storage and not the value
             * (15.7.3: the result is the name of the type the entry
             * referenced has), so here it is a local of its own.  As one
             * symbol, REAL ENT in an INTEGER FUNCTION made the function's
             * own result REAL. */
            if (f77_urty[e] != f77_urty[u] || f77_urlog[e] != f77_urlog[u] ||
                (f77_urty[u] == TY_CHAR && f77_urlen[e] != f77_urlen[u])) continue;
            if (f77_stfb_n < F77_MAX_STFB) {
                strcpy(f77_stfb_name[f77_stfb_n], f77_unit_rname(e));
                f77_stfb_sym[f77_stfb_n] = f77_result_sym;
                f77_stfb_n = f77_stfb_n + 1;
            }
        }
    }
}

/* Is the assembled statement a specification statement for the purpose
 * of compiling an ENTRY: a declaration, or a statement function? */
static int f77_is_spec_stmt(void) {
    int cls;
    int i;
    int eq;
    cls = f77_classify();
    if (f77_stmt_is_declaration(cls)) return 1;
    if (cls != S_ASSIGN) return 0;
    i = 0;
    while (i < lx_stmt_len && (lx_isalpha(lx_stmt[i]) || lx_isdigit(lx_stmt[i]))) i = i + 1;
    if (i == 0 || i >= lx_stmt_len || lx_stmt[i] != '(') return 0;
    eq = f77_toplevel('=', 0);
    if (eq < 0 || f77_match_paren(i) != eq) return 0;
    {
        char nm[F77_MAX_NAME];
        int sf;
        if (i >= F77_MAX_NAME) return 0;
        memcpy(nm, lx_stmt, i); nm[i] = 0;
        sf = f77_sym_find(nm);
        if (sf >= 0 && (f77_srank[sf] > 0 || f77_sty[sf] == TY_CHAR)) return 0;
    }
    return 1;
}

/* --- formatted I/O ---------------------------------------------------- */

/* WRITE and READ share the list walkers (f77_wr_one and friends):
 * implied-DOs, whole arrays, and the comma structure are identical in
 * both directions.  f77_io_rd flips the leaves -- a WRITE leaf loads a
 * value and hands it to f77_wr_*, a READ leaf takes the item's ADDRESS
 * and hands it to f77_rd_*, which stores through it. */
static int f77_io_rd;

/* Emit the call that hands one item to the runtime, choosing the entry
 * point by the item's type.  Doubles travel as an aligned register pair
 * (tags 1/2), which is the ABI a C callee taking a double expects. */
static void f77_wr_item(int v, int vty, int vhi) {
    int cb;
    int r;
    cb = h_ncarg;
    if (vty == TY_DCPLX) {
        f77_carg(f77_dcx_arg(v), 0);
        r = hi_emit(HI_CALL, TY_INT, -1, -1, 1, "f77_wr_z");
        h_cbase[r] = cb; f77_dtf_after(r);
        return;
    }
    if (vty == TY_CPLX) {
        f77_carg(v, 0);
        f77_carg(vhi, 0);
        r = hi_emit(HI_CALL, TY_INT, -1, -1, 2, "f77_wr_c");
        h_cbase[r] = cb; f77_dtf_after(r);
        return;
    }
    if (vty == TY_DOUBLE) {
        f77_carg(v, 1);
        f77_carg(vhi, 2);
        r = hi_emit(HI_CALL, TY_INT, -1, -1, 2, "f77_wr_d");
    } else if (vty == TY_FLOAT) {
        f77_carg(v, 0);
        r = hi_emit(HI_CALL, TY_INT, -1, -1, 1, "f77_wr_r");
    } else if (v == f77_nar_ld && vty == TY_INT) {
        /* fort370: an INTEGER*2 or LOGICAL*1 item, its width with it --
         * A editing writes its bytes */
        f77_carg(v, 0);
        f77_carg(f77_iconst(f77_tysize(f77_nar_ty)), 0);
        r = hi_emit(HI_CALL, TY_INT, -1, -1, 2, "f77_wr_in");
    } else {
        f77_carg(v, 0);
        r = hi_emit(HI_CALL, TY_INT, -1, -1, 1, "f77_wr_i");
    }
    h_cbase[r] = cb; f77_dtf_after(r);
}

/* READ leaf: hand the runtime the item's address to store through.
 * INTEGER and LOGICAL both travel as TY_INT; the runtime tells I and L
 * apart by the format descriptor, not the type. */
static void f77_rd_item(int addr, int ty) {
    int cb;
    int r;
    if (ty == TY_DERIVED) { f77_io_derived(addr, f77_rd_dt); return; }
    if (f77_io_unf) {
        int args[2];
        args[0] = addr;
        args[1] = (ty == TY_CHAR) ? f77_rd_len : f77_iconst(f77_tysize(ty));
        f77_call_i("f77_ru", 2, args);
        return;
    }
    if (ty == TY_CHAR) {
        int args[2];
        args[0] = addr; args[1] = f77_rd_len;
        f77_call_i("f77_rd_s", 2, args);
        return;
    }
    if (ty == TY_SHORT || ty == F77_TY_BYTE) {
        /* fort370: an INTEGER*2 or LOGICAL*1, its width with it: the
         * runtime keeps the low bytes (H keeps 4464 of 70000), and A
         * editing reads its bytes */
        int args[2];
        args[0] = addr; args[1] = f77_iconst(f77_tysize(ty));
        f77_call_i("f77_rd_in", 2, args);
        return;
    }
    cb = h_ncarg;
    f77_carg(addr, 0);
    if (ty == TY_DCPLX)
        r = hi_emit(HI_CALL, TY_INT, -1, -1, 1, "f77_rd_z");
    else if (ty == TY_CPLX)
        r = hi_emit(HI_CALL, TY_INT, -1, -1, 1, "f77_rd_c");
    else if (ty == TY_DOUBLE)
        r = hi_emit(HI_CALL, TY_INT, -1, -1, 1, "f77_rd_d");
    else if (ty == TY_FLOAT)
        r = hi_emit(HI_CALL, TY_INT, -1, -1, 1, "f77_rd_r");
    else
        r = hi_emit(HI_CALL, TY_INT, -1, -1, 1, "f77_rd_i");
    h_cbase[r] = cb; f77_dtf_after(r);
}

/* A READ list item must be a variable or an array element -- somewhere
 * to store.  Same address recipe as f77_actual_addr's simple path,
 * including the address-taking escape on a split double's hi slot: the
 * runtime stores 8 contiguous bytes through the lo address, so both
 * halves must stay in memory. */
static int f77_rd_target(int *tyo) {
    int s;
    if (lx_t != T_NAME) {
        f77_error("READ list item must be a variable or array element");
        *tyo = TY_INT;
        return f77_iconst(0);
    }
    s = f77_sym(lex_name);
    if (f77_sparam[s]) {
        f77_error("cannot READ into a PARAMETER");
        *tyo = TY_INT;
        return f77_iconst(0);
    }
    f77_sstored[s] = 1;
    f77_tok();
    if (f77_sptr[s] && f77_srank[s] == 0) s = f77_ptr_deref(s);
    if (f77_sty[s] == TY_DERIVED && f77_desig_follows()) s = f77_dt_desig(s);
    if (f77_sptr[s] && f77_srank[s] == 0) s = f77_ptr_deref(s);
    *tyo = f77_mty(s);
    if (f77_sty[s] == TY_DERIVED) {
        /* a structure: its components (f77_rd_item) */
        f77_rd_dt = f77_sdt[s];
        if (f77_srank[s] > 0 && lx_t == T_LP) { f77_tok(); return f77_subscript_addr(s); }
        if (f77_srank[s] > 0) { f77_error("an array of structures as a READ item is not supported yet"); return f77_iconst(0); }
        return f77_sval[s];
    }
    if (f77_sty[s] == TY_CHAR) {
        int a;
        a = f77_char_ref(s);
        f77_rd_len = ex_len;
        return a;
    }
    if (lx_t == T_LP && f77_srank[s] > 0) {
        f77_tok();
        return f77_subscript_addr(s);
    }
    if (f77_shi[s] >= 0)
        hi_emit(HI_ADDI, HL_ADDR_TY, f77_shi[s], -1, 0, NULL);
    return f77_sval[s];
}

/* Does the parenthesised group starting at `open` look like an
 * implied-DO?  It does when the group contains a top-level `=` -- an
 * ordinary parenthesised expression never has one.  Reports the offset
 * just past the closing paren, the `=`, where the items start, and
 * where the control variable begins. */
static int f77_implied_do_spans(int open, int *close_off, int *eq_off,
                                int *items_off, int *ctl_off) {
    int i;
    int depth;
    int eq;
    int comma;

    if (open >= lx_stmt_len || lx_stmt[open] != '(') return 0;
    depth = 0;
    eq = -1;
    comma = -1;
    i = open;
    while (i < lx_stmt_len) {
        if (lx_stmt[i] == '\'') {
            i = i + 1;
            while (i < lx_stmt_len && lx_stmt[i] != '\'') i = i + 1;
        } else if (lx_stmt[i] == '(') depth = depth + 1;
        else if (lx_stmt[i] == ')') {
            depth = depth - 1;
            if (depth == 0) break;
        } else if (depth == 1) {
            if (f77_eq_is_assign(i) && eq < 0) eq = i;
            else if (lx_stmt[i] == ',' && eq < 0) comma = i;
        }
        i = i + 1;
    }
    if (i >= lx_stmt_len || eq < 0 || comma < 0) return 0;
    *close_off = i + 1;
    *eq_off = eq;
    *items_off = open + 1;
    *ctl_off = comma + 1;
    return 1;
}

/* One element of array s in an I/O list, at addr: read or written by its
 * type and the statement's kind. */
static void f77_io_chars(int addr, int len) {
    int args[2];
    args[0] = addr;
    args[1] = len;
    if (f77_io_unf) f77_call_i(f77_io_rd ? "f77_ru" : "f77_wu", 2, args);
    else f77_call_i(f77_io_rd ? "f77_rd_s" : "f77_wr_a", 2, args);
}

static void f77_io_elem(int s, int addr) {
    int v;
    int vhi;
    if (f77_sty[s] == TY_DERIVED) { f77_io_derived(addr, f77_sdt[s]); return; }
    if (f77_io_unf) {
        int args[2];
        args[0] = addr;
        args[1] = (f77_sty[s] == TY_CHAR && f77_slen[s] < 0) ? f77_slenv[s] : f77_iconst(f77_esize(s));
        f77_call_i(f77_io_rd ? "f77_ru" : "f77_wu", 2, args);
    } else if (f77_sty[s] == TY_CHAR) {
        int args[2];
        args[0] = addr;
        args[1] = (f77_slen[s] >= 0) ? f77_iconst(f77_slen[s]) : f77_slenv[s];
        f77_call_i(f77_io_rd ? "f77_rd_s" : "f77_wr_a", 2, args);
    } else if (f77_io_rd) {
        f77_rd_item(addr, f77_mty(s));
    } else {
        v = f77_load_at(addr, f77_mty(s));
        vhi = ex_hi;
        /* a LOGICAL array's elements are T or F, as a LOGICAL element's
         * are (f77_wr_one): written as INTEGERs before, 1 and 0 */
        if (f77_slog[s] && f77_sty[s] == TY_INT) f77_call_i("f77_wr_l", 1, &v);
        else f77_wr_item(v, f77_sty[s], vhi);
    }
}

/* One element of a whole array in an I/O list, `off` its element number. */
static void f77_whole_item(int s, int off) {
    int byte;
    byte = f77_elem_bytes(s, off);
    f77_io_elem(s, hi_emit(HI_ADD, HL_ADDR_TY, f77_salloc[s] ? f77_desc_base(s) : f77_sval[s], byte, 0, NULL));
}

/* A section in an I/O list (Fortran 90), lx_t past its '(': its elements in
 * array element order, the first triplet fastest. */
static void f77_io_section(int s) {
    int idx[F77_MAX_RANK]; int trip[F77_MAX_RANK];
    int lo[F77_MAX_RANK]; int hi[F77_MAX_RANK]; int st[F77_MAX_RANK];
    F77Loop lp[F77_MAX_RANK];
    int cur[F77_MAX_RANK];
    int k;
    int soff; int slen;
    if (f77_section_subs(s, idx, trip, lo, hi, st) < 0) return;
    soff = -1; slen = -1;
    if (f77_sty[s] == TY_CHAR && lx_t == T_LP) {     /* C(:)(2:3): a substring of each */
        int clen;
        slen = f77_char_lenv(s, &clen);
        soff = f77_substr_off(slen, clen);
        if (soff < 0) return;
        slen = ex_len;
    }
    for (k = f77_srank[s] - 1; k >= 0; k--)
        if (trip[k]) f77_loop_begin(&lp[k], lo[k], hi[k], st[k]);
    for (k = 0; k < f77_srank[s]; k++)
        cur[k] = trip[k] ? f77_sec_loopv(lo[k], hi_emit(HI_LOAD, TY_INT, lp[k].idx, -1, 0, NULL)) : idx[k];
    if (soff >= 0)
        f77_io_chars(hi_emit(HI_ADD, HL_ADDR_TY, f77_elem_addr(s, cur, f77_srank[s]), soff, 0, NULL), slen);
    else
        f77_io_elem(s, f77_elem_addr(s, cur, f77_srank[s]));
    for (k = 0; k < f77_srank[s]; k++)
        if (trip[k]) f77_loop_end(&lp[k]);
}

/* Column-major expansion of an unsubscripted array in an I/O list. */
static void f77_wr_whole_array(int s) {
    int rank;
    int k;
    int iv[F77_MAX_RANK];
    int trip[F77_MAX_RANK];
    int b_test[F77_MAX_RANK];
    int b_body[F77_MAX_RANK];
    int b_exit[F77_MAX_RANK];
    int c;
    int t;
    int idx;
    int off;
    int cstride;

    rank = f77_srank[s];
    if (f77_sashape[s]) {
        /* assumed shape: its elements through the strides, first
         * dimension fastest */
        F77Loop lp[F77_MAX_RANK];
        int cur[F77_MAX_RANK];
        int lo; int hi;
        for (k = rank - 1; k >= 0; k--) {
            f77_dim_bounds(s, k, &lo, &hi);
            f77_loop_begin(&lp[k], lo, hi, f77_iconst(1));
        }
        for (k = 0; k < rank; k++) cur[k] = hi_emit(HI_LOAD, TY_INT, lp[k].idx, -1, 0, NULL);
        f77_io_elem(s, f77_elem_addr(s, cur, rank));
        for (k = 0; k < rank; k++) f77_loop_end(&lp[k]);
        return;
    }
    if (f77_adjustable(s) || f77_salloc[s]) {
        /* fort370: an adjustable array's extents are run-time values;
         * its elements, in storage order, are one run of the product of
         * them -- one loop over the element number */
        int n;
        n = f77_iconst(1);
        for (k = 0; k < rank; k++)
            n = hi_emit(HI_MUL, TY_INT, n, f77_salloc[s] ? f77_desc_load(s, 8 + 8 * k) :
                        f77_sextv[s][k] >= 0 ? f77_sextv[s][k] : f77_iconst(f77_sext[s][k]), 0, NULL);
        f77_frame = f77_frame + 4;
        iv[0] = hi_emit(HI_ALLOCA, TY_INT, -1, -1, 0 - f77_frame, NULL);
        f77_alloca_add(iv[0], 0 - f77_frame);
        hi_emit(HI_STORE, TY_INT, iv[0], f77_iconst(0), 0, NULL);
        b_test[0] = hir_new_block();
        b_body[0] = hir_new_block();
        b_exit[0] = hir_new_block();
        f77_goto_blk(b_test[0]);
        f77_begin_blk(b_test[0]);
        c = hi_emit(HI_LOAD, TY_INT, iv[0], -1, 0, NULL);
        c = hi_emit(HI_SLT, TY_INT, c, n, 0, NULL);
        hi_emit(HI_BRC, TY_VOID, c, b_body[0], b_exit[0], NULL);
        f77_cur_blk_live = 0;
        f77_begin_blk(b_body[0]);
        off = hi_emit(HI_LOAD, TY_INT, iv[0], -1, 0, NULL);
        f77_whole_item(s, off);
        idx = hi_emit(HI_LOAD, TY_INT, iv[0], -1, 0, NULL);
        idx = hi_emit(HI_ADDI, TY_INT, idx, -1, 1, NULL);
        hi_emit(HI_STORE, TY_INT, iv[0], idx, 0, NULL);
        hi_emit(HI_BR, TY_VOID, -1, -1, b_test[0], NULL);
        f77_cur_blk_live = 0;
        f77_begin_blk(b_exit[0]);
        return;
    }
    for (k = rank - 1; k >= 0; k--) {
        f77_frame = f77_frame + 4;
        iv[k] = hi_emit(HI_ALLOCA, TY_INT, -1, -1, 0 - f77_frame, NULL);
        f77_alloca_add(iv[k], 0 - f77_frame);
        f77_frame = f77_frame + 4;
        trip[k] = hi_emit(HI_ALLOCA, TY_INT, -1, -1, 0 - f77_frame, NULL);
        f77_alloca_add(trip[k], 0 - f77_frame);
        hi_emit(HI_STORE, TY_INT, iv[k], f77_iconst(f77_slo[s][k]), 0, NULL);
        hi_emit(HI_STORE, TY_INT, trip[k], f77_iconst(f77_sext[s][k]), 0, NULL);
        b_test[k] = hir_new_block();
        b_body[k] = hir_new_block();
        b_exit[k] = hir_new_block();
        f77_goto_blk(b_test[k]);
        f77_begin_blk(b_test[k]);
        c = hi_emit(HI_LOAD, TY_INT, trip[k], -1, 0, NULL);
        c = hi_emit(HI_SGT, TY_INT, c, f77_iconst(0), 0, NULL);
        hi_emit(HI_BRC, TY_VOID, c, b_body[k], b_exit[k], NULL);
        f77_cur_blk_live = 0;
        f77_begin_blk(b_body[k]);
    }
    off = f77_iconst(0);
    cstride = 1;
    for (k = 0; k < rank; k++) {
        idx = hi_emit(HI_LOAD, TY_INT, iv[k], -1, 0, NULL);
        if (f77_slo[s][k] != 0)
            idx = hi_emit(HI_ADDI, TY_INT, idx, -1, 0 - f77_slo[s][k], NULL);
        if (cstride != 1)
            idx = hi_emit(HI_MUL, TY_INT, idx, f77_iconst(cstride), 0, NULL);
        off = hi_emit(HI_ADD, TY_INT, off, idx, 0, NULL);
        cstride = cstride * f77_sext[s][k];
    }
    f77_whole_item(s, off);
    for (k = 0; k < rank; k++) {
        idx = hi_emit(HI_LOAD, TY_INT, iv[k], -1, 0, NULL);
        idx = hi_emit(HI_ADDI, TY_INT, idx, -1, 1, NULL);
        hi_emit(HI_STORE, TY_INT, iv[k], idx, 0, NULL);
        t = hi_emit(HI_LOAD, TY_INT, trip[k], -1, 0, NULL);
        t = hi_emit(HI_ADDI, TY_INT, t, -1, -1, NULL);
        hi_emit(HI_STORE, TY_INT, trip[k], t, 0, NULL);
        hi_emit(HI_BR, TY_VOID, -1, -1, b_test[k], NULL);
        f77_cur_blk_live = 0;
        f77_begin_blk(b_exit[k]);
    }
}

static void f77_wr_one(void);

/* An implied-DO `(items, VAR = e1, e2 [, e3])`, lx_t at its '(': 1 when
 * it is one, its loop emitted around items(items_off, ctl_off) -- which
 * parses the items from items_off, stopping before the comma at
 * ctl_off - 1 -- and the scanner left past its ')'; 0, nothing consumed,
 * when it is not.  The loop control sits AFTER the items it governs, so
 * the control spec is parsed first from its own offset, the loop opened,
 * and the scanner then rewound to the items -- which are emitted
 * straight into the body block.  Rewinding is safe here precisely
 * because nothing has been emitted for the items yet.  I/O lists and
 * array constructors share it. */
static void f77_io_ido_items(int items_off, int ctl_off);
static int f77_implied_do(void (*items)(int, int)) {
    {
        int open_off;
        int close_off;
        int eq_off;
        int items_off;
        int ctl_off;
        open_off = (int)(lx_rts - lx_stmt);
        if (lx_t == T_LP &&
            f77_implied_do_spans(open_off, &close_off, &eq_off, &items_off, &ctl_off)) {
            int sv;
            int step, step_hi;
            int count;
            int trip;
            int keep;
            int b_test, b_body, b_exit;

            /* a constructor's variable is the implied DO's own: an I/O
             * list's is the variable */
            f77_scan_from(ctl_off);
            keep = -1;
            count = f77_do_control(&sv, &step, &step_hi, items != f77_io_ido_items ? &keep : 0);
            if (count >= 0 && lx_t != T_RP) { f77_error(F77_DO_SYNTAX); count = -1; }
            if (count < 0) { f77_scan_from(close_off); return 1; }     /* said: on, past it */
            trip = f77_do_head(count, &b_test, &b_body, &b_exit);

            /* Rewind to the items and emit them inside the body: what
             * is array-valued among them evaluated here, once for each
             * value of the variable, and freed before the next. */
            {
                int mk; int end; int tail;
                mk = f77_tfree_mark();
                tail = lx_stmt_len - close_off;      /* the text before it moves */
                end = ctl_off - 1;
                f77_hoist(items_off, &end);
                items(items_off, end + 1);
                f77_tfree_to(mk);
                close_off = lx_stmt_len - tail;
            }

            f77_do_tail(sv, step, step_hi, trip, b_body, b_exit);
            if (keep >= 0) {
                int kv;
                kv = hi_emit(HI_LOAD, TY_INT, keep, -1, 0, NULL);
                f77_store_sym_val(sv, kv, TY_INT, -1);
            }

            /* Continue after the implied-DO's closing paren. */
            f77_scan_from(close_off);
            return 1;
        }
    }
    return 0;
}

/* An I/O list's implied-DO items. */
static void f77_io_ido_items(int items_off, int ctl_off) {
    int tail;
    tail = lx_stmt_len - ctl_off;        /* an item's own implied DO may move the text */
    f77_scan_from(items_off);
    for (;;) {
        f77_wr_one();
        if (lx_t != T_COMMA) break;
        if ((int)(lx_rts - lx_stmt) >= lx_stmt_len - tail - 1) break;
        f77_tok();
        if ((int)(lx_rts - lx_stmt) >= lx_stmt_len - tail) break;
    }
}

/* One element of an output list: an expression, a character constant,
 * or an implied-DO `(items, VAR = e1, e2 [, e3])`, which becomes a real
 * loop around the item calls. */
static void f77_wr_list(void);
static void f77_wr_value(int v);

static void f77_wr_one(void) {
    int v;
    int vty;
    int vhi;
    int cb;
    int r;

    if (lx_t == T_SCON && f77_io_rd) {
        f77_error("a character constant cannot be a READ list item");
        return;
    }
    if (lx_t == T_NAME && f77_sym_find(lex_name) >= 0) {
        /* an array is declared: a name not yet a symbol is a scalar or
         * a function, which the expression below makes of it (making
         * it here had IMPLICIT NONE refuse TRIM) */
        int s;
        int after;
        s = f77_sym_find(lex_name);
        after = (int)(lx_rte - lx_stmt);
        if (f77_srank[s] > 0 &&
            (after >= lx_stmt_len || lx_stmt[after] != '(')) {
            f77_tok();
            f77_wr_whole_array(s);
            return;
        }
        if (f77_srank[s] > 0) {
            int off;
            off = (int)(lx_rts - lx_stmt);
            f77_tok();
            if (lx_t == T_LP && f77_paren_has_colon()) {
                /* a section, a CHARACTER one's substring after it:
                 * unless more follows (A(1:3)+1 is an array expression) */
                int end;
                end = f77_match_paren((int)(lx_rts - lx_stmt));
                if (f77_sty[s] == TY_CHAR && end < lx_stmt_len && lx_stmt[end] == '(' && f77_paren_has_colon_at(end))
                    end = f77_match_paren(end);
                if (end >= lx_stmt_len || lx_stmt[end] == ',' || lx_stmt[end] == ')') {
                    f77_tok();
                    f77_io_section(s);
                    return;
                }
            }
            f77_scan_from(off);
        }
    }

    /* Implied-DO: `(items, VAR = e1, e2 [, e3])` */
    if (lx_t == T_LP && f77_implied_do(f77_io_ido_items)) return;

    if (f77_io_rd) {
        int a;
        if (lx_t == T_NAME && (a = f77_sym_find(lex_name)) >= 0) f77_do_var_chk(a);
        a = f77_rd_target(&vty);
        f77_rd_item(a, vty);
        return;
    }
    v = f77_expr();
    f77_wr_value(v);
}

/* Write the value f77_expr just left (ex_ty, ex_hi, ex_len, ex_log). */
static void f77_wr_value(int v) {
    if (ex_ty == TY_DERIVED) { f77_io_derived(v, ex_dt); return; }
    if (f77_io_unf) {
        /* raw bytes: a character value is an address already; anything
         * else goes through a temporary */
        int args[2];
        if (ex_ty == TY_CHAR) { args[0] = v; args[1] = ex_len; }
        else if (v == f77_nar_ld && ex_ty == TY_INT) {
            /* fort370: an INTEGER*2 or LOGICAL*1 item, at its width */
            int tmp;
            tmp = f77_char_temp(4);
            f77_store_at(tmp, f77_nar_ty, v, TY_INT, -1);
            args[0] = tmp; args[1] = f77_iconst(f77_tysize(f77_nar_ty));
        } else {
            int tmp;
            tmp = f77_char_temp(f77_tysize(ex_ty));
            f77_store_at(tmp, ex_ty, v, ex_ty, ex_hi);
            args[0] = tmp; args[1] = f77_iconst(f77_tysize(ex_ty));
        }
        f77_call_i("f77_wu", 2, args);
        return;
    }
    if (ex_ty == TY_CHAR) {
        int args[2];
        args[0] = v; args[1] = ex_len;
        f77_call_i("f77_wr_a", 2, args);
        return;
    }
    if (ex_ty == TY_INT && ex_log) {
        /* T or F (list-directed), or by the L descriptor */
        f77_call_i("f77_wr_l", 1, &v);
        return;
    }
    f77_wr_item(v, ex_ty, ex_hi);
}

static int f77_av_operand(int from, int to);
static int f77_text_replace(int b, int e, int s);
static int f77_text_is_operand(int sy, int from, int to);

/* Is the text [from, to) CHARACTER array sy itself: whole, an element or
 * a section, a substring of either after it? */
static int f77_text_is_char_operand(int sy, int from, int to) {
    int i;
    i = from + (int)strlen(f77_sname[sy]);
    if (i == to || f77_text_is_operand(sy, from, to)) return 1;
    if (i >= to || lx_stmt[i] != '(') return 0;
    i = f77_match_paren(i);
    return i < to && lx_stmt[i] == '(' && f77_match_paren(i) == to;
}

/* A write-list item [b, e) that is an array expression over CHARACTER
 * array sy (its name at at): loops over its shape, the item parsed in
 * them, each element written as it is reached. */
static void f77_wr_aex(int b, int e, int sy, int at) {
    int ext[F77_MAX_RANK];
    int cnt[F77_MAX_RANK];
    F77AexSave asv;
    F77Loop cl[F77_MAX_RANK];
    int nt; int j; int v;
    nt = f77_aex_shape(sy, at, ext);
    if (nt < 0) return;
    for (j = nt - 1; j >= 0; j--)
        f77_loop_begin(&cl[j], f77_iconst(0), hi_emit(HI_ADDI, TY_INT, ext[j], -1, -1, NULL), f77_iconst(1));
    for (j = 0; j < nt; j++) cnt[j] = hi_emit(HI_LOAD, TY_INT, cl[j].idx, -1, 0, NULL);
    f77_aex_enter(&asv, nt, cnt, ext);
    v = f77_expr_at(b, e);
    f77_aex_leave(&asv);
    f77_wr_value(v);
    for (j = 0; j < nt; j++) f77_loop_end(&cl[j]);
}

static void f77_wr_list(void) {
    int mk; int from; int end; int nerr0;
    if (lx_t == T_EOF) return;
    /* array-valued intrinsics and constructors in the list, evaluated
     * first (f77_hoist), freed once the list is written */
    mk = f77_tfree_mark();
    from = (int)(lx_rts - lx_stmt);
    end = lx_stmt_len;
    nerr0 = f77_nerr;
    if (f77_hoist(from, &end)) f77_scan_from(from);
    for (;;) {
        if (f77_nerr > nerr0) break;         /* said: the text it left would only be said again */
        /* an item that is an array expression other than an array or a
         * section is evaluated into a hidden array, written as one (an
         * implied DO's own items are f77_wr_one's) */
        int b; int ic; int iq; int ii; int il;
        b = (int)(lx_rts - lx_stmt);
        if (lx_t != T_LP || !f77_implied_do_spans(b, &ic, &iq, &ii, &il)) {
            int e; int d; int sy; int at;
            d = 0;
            for (e = b; e < lx_stmt_len; e++) {
                if (lx_stmt[e] == '\'') { e = e + 1; while (e < lx_stmt_len && lx_stmt[e] != '\'') e = e + 1; continue; }
                if (lx_stmt[e] == '(') d = d + 1;
                else if (lx_stmt[e] == ')') d = d - 1;
                else if (lx_stmt[e] == ',' && d == 0) break;
            }
            sy = f77_aex_first(b, e, &at);
            if (sy >= 0 && f77_sty[sy] == TY_CHAR && !(at == b && f77_text_is_char_operand(sy, b, e))) {
                /* one with a CHARACTER array in it: written element by
                 * element, in array element order */
                int nerr0;
                nerr0 = f77_nerr;
                if (f77_io_rd) { f77_error("a READ list item is a variable, not an expression"); break; }
                f77_wr_aex(b, e, sy, at);
                if (f77_nerr > nerr0) break;
                f77_scan_from(e);
                if (lx_t != T_COMMA) break;
                f77_tok();
                continue;
            }
            if (sy >= 0 && f77_sty[sy] != TY_CHAR && !(at == b && f77_text_is_operand(sy, b, e))) {
                int h; int nerr0;
                nerr0 = f77_nerr;
                h = f77_av_operand(b, e);
                if (h < 0) break;
                f77_text_replace(b, e, h);
                if (f77_nerr > nerr0) break;
                f77_scan_from(b);
            }
        }
        f77_wr_one();
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
    f77_tfree_to(mk);
}

/* Length of the format the runtime will walk: a CHARACTER's ex_len,
 * a FORMAT statement's interned length, -1 for an ASSIGNed label
 * (those strings are NUL-terminated), 0 when there is no format. */
static int f77_fmt_len_arg(int fmt_label) {
    int fs;
    if (fmt_label == -3) return f77_fmt_dyn_len;
    if (fmt_label == -2) return f77_iconst(-1);
    if (fmt_label >= 0) {
        fs = f77_find_format(fmt_label);
        if (fs < 0) return f77_iconst(-1);
        return f77_iconst(lex_str_len[fs]);
    }
    return f77_iconst(0);
}

/* Emit the f77_wr_begin call: unit number, plus the format string or a
 * null pointer for list-directed (FMT=*) output, plus the format length. */
static void f77_wr_begin(int unit_val, int fmt_label) {
    int cb;
    int r;
    int fs;
    int fa;
    cb = h_ncarg;
    f77_carg(unit_val, 0);
    if (f77_io_int) {
        f77_carg(f77_io_int_len, 0);
        f77_carg(f77_io_int_nrec, 0);
    }
    if (fmt_label == -3) {
        fa = f77_fmt_dyn;
    } else if (fmt_label == -2) {
        fa = f77_fmt_dyn_addr(f77_fmt_dyn);
    } else if (fmt_label >= 0) {
        fs = f77_find_format(fmt_label);
        if (fs < 0) { f77_error("no FORMAT statement with that label"); fs = 0; }
        fa = hi_emit(HI_SADDR, HL_ADDR_TY, -1, -1, fs, NULL);
    } else {
        fa = f77_iconst(0);
    }
    f77_carg(fa, 0);
    f77_carg(f77_fmt_len_arg(fmt_label), 0);
    if (f77_io_int) r = hi_emit(HI_CALL, TY_INT, -1, -1, 5, "f77_wr_begin_int");
    else r = hi_emit(HI_CALL, TY_INT, -1, -1, 3, "f77_wr_begin");
    h_cbase[r] = cb; f77_dtf_after(r);
    f77_io_int = 0;
}

static void f77_wr_finish(void) {
    int r;
    r = hi_emit(HI_CALL, TY_INT, -1, -1, 0, "f77_wr_end");
    h_cbase[r] = h_ncarg;
}

/* fort370: a format the compiler can see -- a FORMAT statement, or a
 * format that is one character constant -- is checked here for what is
 * certainly wrong, which the runtime would otherwise read some other
 * way (fort370 issue 24): an nH that runs past the end of the format,
 * a count with no descriptor after it (5H1234567 is 5H12345 and then
 * 67), a letter that is no edit descriptor, I F E D G or L without its
 * width, and parentheses that do not match; what follows the last )
 * is ignored, as F77 says.  What IBM's compilers took,
 * a comma left out between two items among them, is taken here too.
 * In a FORMAT statement the lexer has made each nH a quoted string
 * already, so both forms are read. */
static int f77_fmt_digits(const char *s, int n, int *i) {
    int v;
    v = 0;
    while (*i < n && s[*i] == ' ') *i = *i + 1;
    if (*i >= n || s[*i] < '0' || s[*i] > '9') return -1;
    while (*i < n && ((s[*i] >= '0' && s[*i] <= '9') || s[*i] == ' ')) {
        if (s[*i] != ' ') v = v * 10 + (s[*i] - '0');
        *i = *i + 1;
    }
    return v;
}
/* the next character that is not a blank, or 0 at the end; blanks in a
 * format are not significant outside its strings (fort370 issue 25) */
static int f77_fmt_peek(const char *s, int n, int *i) {
    while (*i < n && s[*i] == ' ') *i = *i + 1;
    return *i < n ? s[*i] : 0;
}
static void f77_fmt_bad(const char *what) {
    char m[96];
    strcpy(m, "FORMAT: ");
    strcat(m, what);
    f77_error(m);
}
static void f77_check_format(const char *s, int n) {
    int i, depth, c, k, cnt;
    int nh;
    nh = 0;
    while (n > 0 && s[n - 1] == ' ') n = n - 1;
    i = 0;
    while (i < n && s[i] == ' ') i = i + 1;
    if (i >= n || s[i] != '(') { f77_fmt_bad("a format begins with ("); return; }
    i = i + 1;
    depth = 1;
    while (i < n) {
        c = s[i];
        if (c == ' ' || c == ',' || c == '/' || c == ':') { i = i + 1; continue; }
        if (c == ')') {
            depth = depth - 1;
            i = i + 1;
            if (depth == 0) return;       /* what follows is ignored (F77 13.1.1) */
            continue;
        }
        if (c == '(') { depth = depth + 1; i = i + 1; continue; }
        if (c == '\'' || c == '"') {
            int q;
            q = c;
            i = i + 1;
            for (;;) {
                if (i >= n) { f77_fmt_bad("a quoted string runs past the end of the format"); return; }
                if (s[i] == q) {
                    if (i + 1 < n && s[i + 1] == q) { i = i + 2; continue; }
                    i = i + 1;
                    break;
                }
                i = i + 1;
            }
            continue;
        }
        cnt = -1;
        if (c == '+' || c == '-') {          /* a scale factor's sign: -2P */
            i = i + 1;
            cnt = f77_fmt_digits(s, n, &i);
            k = f77_fmt_peek(s, n, &i);
            if (cnt < 0 || (k != 'P' && k != 'p')) { f77_fmt_bad("a sign belongs to a scale factor, nP"); return; }
        } else if (c >= '0' && c <= '9') {
            cnt = f77_fmt_digits(s, n, &i);
        }
        if (f77_fmt_peek(s, n, &i) == 0) { f77_fmt_bad("the format ends without its )"); return; }
        c = s[i];
        if (c >= 'a' && c <= 'z') c = c - 'a' + 'A';
        if (cnt < 0 && c == 'H') { f77_fmt_bad("H needs its count, nH"); return; }
        if (cnt >= 0 && c == 'H') {
            if (cnt == 0) { f77_fmt_bad("0H is no Hollerith string"); return; }
            if (i + 1 + cnt > n) {
                char m[80];
                sprintf(m, "%dH wants %d characters, and the format has %d left", cnt, cnt, n - i - 1);
                f77_fmt_bad(m);
                return;
            }
            i = i + 1 + cnt;
            if (nh == 0) f77_deleted("the H edit descriptor");
            nh = nh + 1;
            continue;
        }
        if (cnt >= 0 && c == '(') { depth = depth + 1; i = i + 1; continue; }   /* a group repeated */
        if (cnt >= 0 && (c == 'X' || c == 'P')) { i = i + 1; continue; }
        if (c == 'X') { i = i + 1; continue; }        /* X alone: IBM's 1X */
        if (c == 'T') {
            i = i + 1;
            k = f77_fmt_peek(s, n, &i);
            if (k == 'L' || k == 'R' || k == 'l' || k == 'r') i = i + 1;
            if (f77_fmt_digits(s, n, &i) < 0) { f77_fmt_bad("T, TL and TR take a column"); return; }
            continue;
        }
        if (c == 'S') {
            i = i + 1;
            k = f77_fmt_peek(s, n, &i);
            if (k == 'P' || k == 'S' || k == 'p' || k == 's') i = i + 1;
            continue;
        }
        if (c == 'B') {
            int j;
            j = i + 1;
            k = f77_fmt_peek(s, n, &j);
            if (k == 'N' || k == 'Z' || k == 'n' || k == 'z') { i = j + 1; continue; }
        }
        if (c == 'A' || c == 'Z' || c == 'O' || c == 'B') {    /* Bw.m Ow.m Zw.m (F90); A's width may be left out */
            i = i + 1;
            if (f77_fmt_digits(s, n, &i) < 0 && c == 'B') { f77_fmt_bad("B needs a width, Bw or Bw.m"); return; }
            if (c != 'A' && f77_fmt_peek(s, n, &i) == '.') {
                i = i + 1;
                if (f77_fmt_digits(s, n, &i) < 0) { f77_fmt_bad("a . needs digits after it"); return; }
            }
            continue;
        }
        if (c == 'I' || c == 'F' || c == 'E' || c == 'D' || c == 'G' || c == 'L') {
            int w;
            int d;
            i = i + 1;
            if (c == 'E') {                          /* ES, EN (Fortran 90) */
                k = f77_fmt_peek(s, n, &i);
                if (k == 'S' || k == 'N' || k == 's' || k == 'n') i = i + 1;
            }
            w = f77_fmt_digits(s, n, &i);
            if (w < 0) {
                char m[48];
                sprintf(m, "%c needs a width", c);
                f77_fmt_bad(m);
                return;
            }
            if (f77_fmt_peek(s, n, &i) == '.') {
                i = i + 1;
                d = f77_fmt_digits(s, n, &i);
                if (d < 0) { f77_fmt_bad("a . needs digits after it"); return; }
                /* Iw.m: m digits at least, in a field of w (13.5.9.1);
                 * I10.20 printed asterisks (fort370 issue 38, from MV410) */
                if ((c == 'I' || c == 'i') && d > w && w != 0) { f77_fmt_bad("Iw.m needs m no more than w"); return; }
            }
            k = f77_fmt_peek(s, n, &i);
            if ((c == 'E' || c == 'G' || c == 'D') && (k == 'E' || k == 'e')) {
                i = i + 1;
                if (f77_fmt_digits(s, n, &i) < 0) { f77_fmt_bad("Ee needs its digits"); return; }
            }
            continue;
        }
        if (cnt >= 0) {
            f77_fmt_bad(c == ')' || c == ',' ? "a count with no descriptor after it"
                                             : "a count before something that is no edit descriptor");
            return;
        }
        k = c;
        {
            char m[64];
            sprintf(m, "%c is no edit descriptor", k);
            f77_fmt_bad(m);
        }
        return;
    }
    f77_fmt_bad("the format ends without its )");
}

/* WRITE (unit, fmt) list  --  unit and fmt may each be `*`. */
/* The control list of a READ or WRITE: ( [UNIT=]u [, [FMT=]f] [, END=l]
 * [, ERR=l] [, IOSTAT=v] [, REC=r] ) in any order once keyworded.
 * fmt_label: >= 0 a label, -1 list-directed (*), -2 ASSIGNed variable,
 * -3 a CHARACTER expression (both in f77_fmt_dyn), -4 none at all
 * (unformatted). */
static int f77_io_end_label;
static int f77_io_err_label;
static int f77_io_iostat;      /* address of the IOSTAT variable, or -1 */
static int f77_io_rec;         /* REC= value, or -1 */
static int f77_io_adv = -1;    /* ADVANCE= (F90): its value's address and length, or -1 */
static int f77_io_adv_len;
static int f77_io_size;        /* SIZE=: the variable's address, or -1 */
static int f77_io_eor_label;   /* EOR=, or -1 */

/* A unit or a format may be a whole CHARACTER array: an internal file
 * of its elements' records, the concatenation of its elements. */
static int f77_io_fmt_spec1(void);
static int f77_io_fmt_spec(void) {
    int r; int saved;
    saved = f77_char_whole_ok;
    f77_char_whole_ok = 1;
    r = f77_io_fmt_spec1();
    f77_char_whole_ok = saved;
    return r;
}
static int f77_io_fmt_spec1(void) {
    if (lx_t == T_STAR) { f77_tok(); return -1; }
    if (lx_t == T_NAME && f77_nml_find(lex_name) >= 0) {
        /* a NAMELIST group: -5, the group in f77_io_nml */
        f77_io_nml = f77_nml_find(lex_name);
        f77_tok();
        return -5;
    }
    if (lx_t == T_ICON) { int l; l = lex_ival; f77_tok(); return l; }
    if (lx_t == T_SCON || (lx_t == T_NAME && f77_sty[f77_sym(lex_name)] == TY_CHAR)) {
        /* fort370: a format that is one character constant is checked
         * as a FORMAT statement is (fort370 issue 24) */
        if (lx_t == T_SCON && f77_inline_depth == 0) {
            int sidx, slen;
            sidx = lex_sidx; slen = lex_slen;
            f77_fmt_dyn = f77_expr();
            /* the constant itself, not one end of a // */
            if (f77_fmt_dyn >= 0 && h_kind[f77_fmt_dyn] == HI_SADDR && h_val[f77_fmt_dyn] == sidx)
                f77_check_format(lex_strpool + lex_str_off[sidx], slen);
            f77_fmt_dyn_len = ex_len;
            return -3;
        }
        {
            /* an unsubscripted CHARACTER array is the concatenation of
             * its elements (F77 13.1.1); a single element is one item. */
            /* an assumed-size one has no known size: walked as before,
             * to its ); an adjustable one's count is the run-time
             * product of its extents */
            int nelem = 1, whole = -1;
            if (lx_t == T_NAME) {
                int s = f77_sym(lex_name);
                int after = (int)(lx_rte - lx_stmt);
                if (f77_srank[s] > 0 && (after >= lx_stmt_len || lx_stmt[after] != '(')) {
                    whole = s;
                    nelem = f77_sym_nelem(s);
                }
            }
            f77_fmt_dyn = f77_expr();
            f77_fmt_dyn_len = ex_len;
            if (whole >= 0 && f77_sassz[whole])
                f77_fmt_dyn_len = f77_iconst(-1);
            else if (whole >= 0 && f77_adjustable(whole)) {
                int k, n = f77_iconst(1);
                for (k = 0; k < f77_srank[whole]; k++)
                    n = hi_emit(HI_MUL, TY_INT, n, f77_sextv[whole][k] >= 0 ? f77_sextv[whole][k] : f77_iconst(f77_sext[whole][k]), 0, NULL);
                f77_fmt_dyn_len = hi_emit(HI_MUL, TY_INT, ex_len, n, 0, NULL);
            } else if (nelem > 1)
                f77_fmt_dyn_len = hi_emit(HI_MUL, TY_INT, ex_len, f77_iconst(nelem), 0, NULL);
            return -3;
        }
    }
    if (lx_t == T_NAME) {
        f77_fmt_dyn = f77_load_sym(f77_sym(lex_name));
        f77_fmt_dyn = f77_cvt(f77_fmt_dyn, &ex_hi, ex_ty, TY_INT);
        f77_tok();
        f77_deleted("an assigned FORMAT");
        return -2;
    }
    f77_error("bad FORMAT specifier");
    return -1;
}

static int f77_io_control1(int is_read, int *unit_val, int *fmt_label);
static int f77_io_control(int is_read, int *unit_val, int *fmt_label) {
    int r; int saved;
    saved = f77_char_whole_ok;
    f77_char_whole_ok = 1;
    r = f77_io_control1(is_read, unit_val, fmt_label);
    f77_char_whole_ok = saved;
    return r;
}
static int f77_io_control1(int is_read, int *unit_val, int *fmt_label) {
    int pos;
    int have_unit;
    char kw[F77_MAX_NAME];
    pos = 0;
    have_unit = 0;
    *fmt_label = -4;
    f77_io_end_label = -1;
    f77_io_err_label = -1;
    f77_io_iostat = -1;
    f77_io_rec = -1;
    f77_io_adv = -1;
    f77_io_size = -1;
    f77_io_eor_label = -1;
    f77_io_int = 0;
    if (lx_t != T_LP) { f77_error("I/O statement needs a control list"); return 0; }
    f77_tok();
    for (;;) {
        int iskw;
        iskw = 0;
        if (lx_t == T_NAME) {
            /* NAME= is a keyword; otherwise the name starts a value */
            int after;
            after = (int)(lx_rte - lx_stmt);
            if (after < lx_stmt_len && lx_stmt[after] == '=' &&
                !(after + 1 < lx_stmt_len && lx_stmt[after + 1] == '=')) {
                strcpy(kw, lex_name);
                f77_tok();
                f77_tok();
                iskw = 1;
            }
        }
        if (!iskw) {
            if (pos == 0) {
                if (lx_t == T_STAR) { *unit_val = f77_iconst(is_read ? 5 : 6); f77_tok(); }
                else *unit_val = f77_io_unit_expr();
                have_unit = 1;
            } else if (pos == 1) {
                *fmt_label = f77_io_fmt_spec();
            } else {
                f77_error("too many positional items in the control list");
                return 0;
            }
            pos = pos + 1;
        } else if (strcmp(kw, "UNIT") == 0) {
            if (lx_t == T_STAR) { *unit_val = f77_iconst(is_read ? 5 : 6); f77_tok(); }
            else *unit_val = f77_io_unit_expr();
            have_unit = 1;
            pos = pos < 1 ? 1 : pos;
        } else if (strcmp(kw, "FMT") == 0 || strcmp(kw, "NML") == 0) {
            *fmt_label = f77_io_fmt_spec();
            if (kw[0] == 'N' && *fmt_label != -5) { f77_error("NML= names a NAMELIST group"); return 0; }
            pos = 2;
        } else if (strcmp(kw, "END") == 0 || strcmp(kw, "ERR") == 0) {
            if (lx_t != T_ICON) { f77_error("END=/ERR= needs a statement label"); return 0; }
            if (kw[1] == 'N') f77_io_end_label = lex_ival; else f77_io_err_label = lex_ival;
            f77_tok();
        } else if (strcmp(kw, "IOSTAT") == 0) {
            int ss;
            if (lx_t != T_NAME) { f77_error("IOSTAT= needs a variable"); return 0; }
            ss = f77_sym(lex_name);
            f77_sstored[ss] = 1;
            f77_tok();
            if (lx_t == T_LP && f77_srank[ss] > 0) { f77_tok(); f77_io_iostat = f77_subscript_addr(ss); }
            else {
                if (f77_shi[ss] >= 0) hi_emit(HI_ADDI, HL_ADDR_TY, f77_shi[ss], -1, 0, NULL);
                f77_io_iostat = f77_sval[ss];
            }
        } else if (strcmp(kw, "REC") == 0) {
            f77_io_rec = f77_expr();
            f77_io_rec = f77_cvt(f77_io_rec, &ex_hi, ex_ty, TY_INT);
        } else if (strcmp(kw, "ADVANCE") == 0) {
            f77_io_adv = f77_expr();
            if (ex_ty != TY_CHAR) { f77_error("ADVANCE= is a CHARACTER value, 'YES' or 'NO'"); return 0; }
            f77_io_adv_len = ex_len;
        } else if (strcmp(kw, "SIZE") == 0) {
            int ss;
            if (lx_t != T_NAME) { f77_error("SIZE= needs an INTEGER variable"); return 0; }
            ss = f77_sym(lex_name);
            f77_tok();
            if (f77_sty[ss] != TY_INT || f77_slog[ss] || f77_snar[ss]) { f77_error("SIZE= needs an INTEGER variable"); return 0; }
            f77_sstored[ss] = 1;
            if (lx_t == T_LP && f77_srank[ss] > 0) { f77_tok(); f77_io_size = f77_subscript_addr(ss); }
            else f77_io_size = f77_sval[ss];
        } else if (strcmp(kw, "EOR") == 0) {
            if (lx_t != T_ICON) { f77_error("EOR= needs a statement label"); return 0; }
            f77_io_eor_label = lex_ival;
            f77_tok();
        } else {
            f77_error("unknown keyword in the control list");
            return 0;
        }
        if (lx_t == T_COMMA) { f77_tok(); continue; }
        break;
    }
    if (lx_t != T_RP) { f77_error("expected ) after the control list"); return 0; }
    f77_tok();
    if (!have_unit) { f77_error("the control list needs a unit"); return 0; }
    /* A CHARACTER unit is an internal file, and an internal file is
     * read and written only with a format (F77 12.2.5): READ('(I5)') N
     * is a format written where the unit goes. */
    if (f77_io_int && (*fmt_label == -4 || *fmt_label == -5)) {
        f77_error("a CHARACTER unit is an internal file and needs a format");
        return 0;
    }
    /* ADVANCE= (F90 9.4.1.8): an external file's formatted transfer with
     * an explicit format; SIZE= and EOR= a non-advancing READ's */
    if (f77_io_adv >= 0 && (f77_io_int || *fmt_label == -1 || *fmt_label == -4 || *fmt_label == -5)) {
        f77_error("ADVANCE= is for an external file and an explicit format");
        return 0;
    }
    if ((f77_io_size >= 0 || f77_io_eor_label >= 0) && (!is_read || f77_io_adv < 0)) {
        f77_error("SIZE= and EOR= are a READ's with ADVANCE=");
        return 0;
    }
    return 1;
}

/* Common tail of READ/WRITE begin: REC= is announced to the runtime
 * before the statement opens. */
static void f77_io_announce(void) {
    if (f77_io_rec >= 0) f77_call_i("f77_set_rec", 1, &f77_io_rec);
    if (f77_io_adv >= 0) {
        int args[3];
        args[0] = f77_io_adv; args[1] = f77_io_adv_len; args[2] = f77_io_size >= 0 ? f77_io_size : f77_iconst(0);
        f77_call_i("f77_io_adv", 3, args);
    }
}

/* After f77_rd_begin: branch on its code -- 1 end of file, 2 error --
 * to END=/ERR=, and store IOSTAT (-1 eof, 1 error, 0 ok). */
static void f77_io_after_read(int r) {
    if (f77_io_iostat >= 0) {
        int c; int v;
        /* iostat = (r == 1) ? -1 : (r == 2) ? 1 : 0 */
        c = hi_emit(HI_SEQ, TY_INT, r, f77_iconst(1), 0, NULL);
        v = f77_select(c, f77_iconst(-1), r);      /* 0 -> 0, 2 -> 2 -> then map 2 -> 1 */
        c = hi_emit(HI_SEQ, TY_INT, r, f77_iconst(2), 0, NULL);
        v = f77_select(c, f77_iconst(1), v);
        hi_emit(HI_STORE, TY_INT, f77_io_iostat, v, 0, NULL);
    }
    if (f77_io_end_label >= 0 || f77_io_err_label >= 0) {
        int b_cont; int c;
        if (f77_io_end_label >= 0) {
            b_cont = hir_new_block();
            c = hi_emit(HI_SEQ, TY_INT, r, f77_iconst(1), 0, NULL);
            hi_emit(HI_BRC, TY_VOID, c, f77_label_blk(f77_io_end_label), b_cont, NULL);
            f77_cur_blk_live = 0;
            f77_begin_blk(b_cont);
        }
        if (f77_io_err_label >= 0) {
            b_cont = hir_new_block();
            c = hi_emit(HI_SEQ, TY_INT, r, f77_iconst(2), 0, NULL);
            hi_emit(HI_BRC, TY_VOID, c, f77_label_blk(f77_io_err_label), b_cont, NULL);
            f77_cur_blk_live = 0;
            f77_begin_blk(b_cont);
        }
    }
}

/* READ or WRITE of a NAMELIST group: the runtime is told the group,
 * then each item's name, kind, address and size (an array's bounds
 * first), and reads or writes the lot at f77_nml_end (runtime/libf77.c,
 * NAMELIST).  A READ's END=, ERR= and IOSTAT= take f77_nml_end's code.
 * (fort370 issue 4.  This front end has no DOUBLE COMPLEX, the runtime's code 5.) */
static int f77_nml_name(char *nm) {
    int sidx;
    sidx = f77_intern_str(nm, (int)strlen(nm));
    return hi_emit(HI_SADDR, HL_ADDR_TY, -1, -1, sidx, NULL);
}
static void f77_nml_io(int unit_val, int reading) {
    int g, k, args[6], r;
    g = f77_io_nml;
    args[0] = unit_val;
    args[1] = f77_nml_name(f77_nml_gname[g]);
    args[2] = f77_iconst((int)strlen(f77_nml_gname[g]));
    args[3] = f77_iconst(reading);
    args[4] = f77_iconst((f77_io_end_label >= 0 ? 1 : 0) |
                         ((f77_io_err_label >= 0 || f77_io_iostat >= 0) ? 2 : 0));
    f77_call_i("f77_nml_begin", 5, args);
    for (k = 0; k < f77_nml_gcount[g]; k++) {
        int s, code, ty, d, n;
        s = f77_nml_isym[f77_nml_gfirst[g] + k];
        ty = f77_sty[s];
        if (ty == TY_CHAR) code = 7;
        else if (ty == TY_CPLX) code = 4;
        else if (ty == TY_DCPLX) code = 5;
        else if (ty == TY_DOUBLE) code = 3;
        else if (ty == TY_FLOAT) code = 2;
        else code = f77_slog[s] ? 6 : 1;
        n = f77_iconst(1);
        for (d = 0; d < f77_srank[s]; d++) {
            int lo, ext;
            lo = f77_slov[s][d] >= 0 ? f77_slov[s][d] : f77_iconst(f77_slo[s][d]);
            ext = f77_sextv[s][d] >= 0 ? f77_sextv[s][d] : f77_iconst(f77_sext[s][d]);
            args[0] = lo;
            args[1] = ext;
            f77_call_i("f77_nml_dim", 2, args);
            n = f77_srank[s] == 1 && d == 0 ? ext : hi_emit(HI_MUL, TY_INT, n, ext, 0, NULL);
        }
        args[0] = f77_nml_name(f77_sname[s]);
        args[1] = f77_iconst((int)strlen(f77_sname[s]));
        args[2] = f77_iconst(code);
        args[3] = f77_sval[s];
        if (ty == TY_CHAR) args[4] = f77_slen[s] >= 0 ? f77_iconst(f77_slen[s]) : f77_slenv[s];
        else args[4] = f77_iconst(f77_esize(s));
        args[5] = n;
        f77_call_i("f77_nml_item", 6, args);
    }
    r = f77_call_i("f77_nml_end", 0, args);
    if (reading) f77_io_after_read(r);
}

/* NAMELIST /GROUP/ item, item... [/GROUP/ ...]: FORTRAN H's, its items
 * variables and arrays of the unit. */
static void f77_stmt_namelist(int skip) {
    f77_scan_from(skip);
    while (lx_t == T_SLASH) {
        int g;
        f77_tok();
        if (lx_t != T_NAME) { f77_error("NAMELIST needs a group name between slashes"); return; }
        if (f77_nml_find(lex_name) >= 0) { f77_error("a NAMELIST group of that name is already defined"); return; }
        if (f77_nnml >= F77_MAX_NML) { f77_error("too many NAMELIST groups in one unit"); return; }
        g = f77_nnml;
        f77_nnml = f77_nnml + 1;
        strncpy(f77_nml_gname[g], lex_name, 31);
        f77_nml_gname[g][31] = 0;
        f77_nml_gfirst[g] = f77_nnmlitem;
        f77_nml_gcount[g] = 0;
        f77_tok();
        if (lx_t != T_SLASH) { f77_error("expected / after the NAMELIST group name"); return; }
        f77_tok();
        while (lx_t == T_NAME) {
            int s;
            s = f77_sym(lex_name);
            if (f77_sexternal[s] || f77_sparam[s]) { f77_error("a NAMELIST item is a variable or an array"); return; }
            if (f77_nnmlitem >= F77_MAX_NMLITEM) { f77_error("too many NAMELIST items in one unit"); return; }
            f77_sstored[s] = 1;
            f77_nml_isym[f77_nnmlitem] = s;
            f77_nnmlitem = f77_nnmlitem + 1;
            f77_nml_gcount[g] = f77_nml_gcount[g] + 1;
            f77_tok();
            if (lx_t == T_COMMA) { f77_tok(); continue; }
            break;
        }
        if (f77_nml_gcount[g] == 0) { f77_error("a NAMELIST group needs at least one item"); return; }
    }
    if (lx_t != T_EOF) f77_error("NAMELIST is /GROUP/ followed by names");
}

static void f77_stmt_write(int skip) {
    int unit_val;
    int fmt_label;
    f77_scan_from(skip);
    if (!f77_io_control(0, &unit_val, &fmt_label)) return;
    /* a WRITE that fails stops the program, so IOSTAT= is 0 (it was left
     * as it had been) */
    if (f77_io_iostat >= 0) hi_emit(HI_STORE, TY_INT, f77_io_iostat, f77_iconst(0), 0, NULL);
    f77_io_announce();
    if (fmt_label == -5) {
        if (lx_t != T_EOF) { f77_error("a NAMELIST WRITE has no list"); return; }
        f77_nml_io(unit_val, 0);
        return;
    }
    if (fmt_label == -4) {
        /* Unformatted: raw bytes, one runtime call per item. */
        int r;
        f77_io_unf = 1;
        f77_call_i("f77_wu_begin", 1, &unit_val);
        f77_wr_list();
        r = hi_emit(HI_CALL, TY_INT, -1, -1, 0, "f77_wu_end");
        h_cbase[r] = h_ncarg;
        f77_io_unf = 0;
        return;
    }
    f77_wr_begin(unit_val, fmt_label);
    f77_wr_list();
    f77_wr_finish();
}

/* PRINT fmt, list  --  always unit 6. */
static void f77_stmt_print(int skip) {
    int fmt_label;
    f77_scan_from(skip);
    fmt_label = f77_io_fmt_spec();
    /* blanks do not count: PRINT * 1234 is PRINT*1234, no list -- a
     * comma is required before one (fort370 issue 38) */
    if (lx_t == T_COMMA) f77_tok();
    else if (lx_t != T_EOF) {
        f77_error("a comma after the format, before the list");
        return;
    }
    f77_io_int = 0;
    f77_io_rec = -1;
    f77_wr_begin(f77_iconst(6), fmt_label);
    f77_wr_list();
    f77_wr_finish();
}

/* READ (unit, fmt [, END=label]) list  --  or  READ fmt, list.
 *
 * The unit may be `*` or 5 (stdin); fmt is a FORMAT label or `*` for
 * list-directed.  END= names the statement to branch to at end of
 * file, checked when the READ begins -- which is what the standard
 * read-until-EOF loop exercises.  ERR= and IOSTAT= are refused
 * honestly, as is unformatted `READ (u)`. */
static void f77_stmt_read(int skip) {
    int unit_val;
    int fmt_label;
    int cb;
    int r;
    int fs;
    int fa;

    f77_scan_from(skip);
    f77_io_int = 0;
    f77_io_end_label = -1;
    f77_io_err_label = -1;
    f77_io_iostat = -1;
    f77_io_rec = -1;

    if (lx_t == T_LP) {
        if (!f77_io_control(1, &unit_val, &fmt_label)) return;
    } else {
        /* READ fmt, list  --  always unit 5. */
        unit_val = f77_iconst(5);
        fmt_label = f77_io_fmt_spec();
        if (lx_t == T_COMMA) f77_tok();         /* READ f, list: the comma required */
        else if (lx_t != T_EOF) {
            f77_error("a comma after the format, before the list");
            return;
        }
    }
    f77_io_announce();

    if (fmt_label == -5) {
        if (lx_t != T_EOF) { f77_error("a NAMELIST READ has no list"); return; }
        f77_nml_io(unit_val, 1);
        return;
    }
    if (fmt_label == -4) {
        int args[2];
        args[0] = unit_val;
        args[1] = f77_iconst((f77_io_end_label >= 0 ? 1 : 0) |
                             ((f77_io_err_label >= 0 || f77_io_iostat >= 0) ? 2 : 0));
        r = f77_call_i("f77_ru_begin", 2, args);
        f77_io_after_read(r);
        f77_io_unf = 1;
        f77_io_rd = 1;
        f77_wr_list();
        f77_io_rd = 0;
        f77_io_unf = 0;
        r = hi_emit(HI_CALL, TY_INT, -1, -1, 0, "f77_ru_end");
        h_cbase[r] = h_ncarg;
        return;
    }

    cb = h_ncarg;
    f77_carg(unit_val, 0);
    if (f77_io_int) {
        f77_carg(f77_io_int_len, 0);
        f77_carg(f77_io_int_nrec, 0);
    }
    if (fmt_label == -3) {
        fa = f77_fmt_dyn;
    } else if (fmt_label == -2) {
        fa = f77_fmt_dyn_addr(f77_fmt_dyn);
    } else if (fmt_label >= 0) {
        fs = f77_find_format(fmt_label);
        if (fs < 0) { f77_error("no FORMAT statement with that label"); fs = 0; }
        fa = hi_emit(HI_SADDR, HL_ADDR_TY, -1, -1, fs, NULL);
    } else {
        fa = f77_iconst(0);
    }
    f77_carg(fa, 0);
    f77_carg(f77_fmt_len_arg(fmt_label), 0);
    f77_carg(f77_iconst((f77_io_end_label >= 0 ? 1 : 0) |
                                 ((f77_io_err_label >= 0 || f77_io_iostat >= 0) ? 2 : 0)), 0);
    if (f77_io_int) r = hi_emit(HI_CALL, TY_INT, -1, -1, 6, "f77_rd_begin_int");
    else r = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "f77_rd_begin");
    h_cbase[r] = cb; f77_dtf_after(r);
    f77_io_int = 0;

    f77_io_after_read(r);

    f77_io_rd = 1;
    f77_wr_list();
    f77_io_rd = 0;
    r = hi_emit(HI_CALL, TY_INT, -1, -1, 0, "f77_rd_end");
    h_cbase[r] = h_ncarg;
    if (f77_io_adv >= 0 && (f77_io_eor_label >= 0 || f77_io_iostat >= 0)) {
        /* the end of the record: IOSTAT -2 (libgfortran's), EOR= taken */
        int e;
        e = f77_call_i("f77_io_eor", 0, NULL);
        if (f77_io_iostat >= 0)
            hi_emit(HI_STORE, TY_INT, f77_io_iostat,
                    f77_select(e, f77_iconst(-2), hi_emit(HI_LOAD, TY_INT, f77_io_iostat, -1, 0, NULL)), 0, NULL);
        if (f77_io_eor_label >= 0) {
            int b_cont;
            b_cont = hir_new_block();
            hi_emit(HI_BRC, TY_VOID, e, f77_label_blk(f77_io_eor_label), b_cont, NULL);
            f77_cur_blk_live = 0;
            f77_begin_blk(b_cont);
        }
    }
}

/* --- OPEN / CLOSE / REWIND -------------------------------------------- */

/* The unit in an OPEN/CLOSE control list: an integer constant, a
 * scalar variable, a PARAMETER, or UNIT=expr.  A leading NAME must be
 * peeked past to tell a keyword item from a positional unit, so a
 * name-led unit is restricted to a bare scalar -- OPEN (NU+1, ...) is
 * not worth the rewind machinery it would need. */
static int f77_io_unit_after_name(char *nm) {
    int s;
    s = f77_sym(nm);
    if (f77_sparam[s]) {
        /* the type with it: every caller converts by ex_ty, which still
         * held the last expression's -- after READ (5, FMT='(A72)') the
         * format's CHARACTER, and CLOSE (NIN) was refused */
        ex_ty = TY_INT; ex_hi = -1; ex_log = 0;
        return f77_iconst(f77_spival[s]);
    }
    return f77_load_sym(s);
}

/* OPEN (unit, FILE='name' [, STATUS='...']) -- FILE must be a
 * character constant until CHARACTER variables exist.  Everything
 * else in the standard's control list is refused honestly. */
static void f77_stmt_open(int skip) {
    int unit_val;
    int have_unit;
    int file_addr; int file_lenv;
    int stat_addr; int stat_lenv;
    int acc_addr; int acc_lenv;
    int form_addr; int form_lenv;
    int blank_addr; int blank_lenv;
    int f9a[4]; int f9l[4];          /* POSITION ACTION PAD DELIM (Fortran 90) */
    int recl_val;
    int err_label;
    int iostat_addr;
    char kw[F77_MAX_NAME];
    int cb;
    int r;

    f77_scan_from(skip);
    have_unit = 0;
    unit_val = -1;
    file_addr = -1; file_lenv = -1;
    stat_addr = -1; stat_lenv = -1;
    acc_addr = -1; acc_lenv = -1;
    form_addr = -1; form_lenv = -1;
    blank_addr = -1; blank_lenv = -1;
    f9a[0] = f9a[1] = f9a[2] = f9a[3] = -1;
    recl_val = -1;
    err_label = -1;
    iostat_addr = -1;
    if (lx_t != T_LP) { f77_error("OPEN needs a control list"); return; }
    f77_tok();
    for (;;) {
        if (lx_t == T_NAME) {
            strcpy(kw, lex_name);
            f77_tok();
            if (lx_t == T_ASSIGN) {
                f77_tok();
                if (strcmp(kw, "UNIT") == 0) {
                    unit_val = f77_expr(); f77_is_integer("a unit");
                    unit_val = f77_cvt(unit_val, &ex_hi, ex_ty, TY_INT);
                    have_unit = 1;
                } else if (strcmp(kw, "FILE") == 0) {
                    file_addr = f77_expr();
                    if (ex_ty != TY_CHAR) { f77_error("FILE= needs a CHARACTER value"); return; }
                    file_lenv = ex_len;
                } else if (strcmp(kw, "STATUS") == 0) {
                    stat_addr = f77_expr();
                    if (ex_ty != TY_CHAR) { f77_error("STATUS= needs a CHARACTER value"); return; }
                    stat_lenv = ex_len;
                } else if (strcmp(kw, "ACCESS") == 0) {
                    int a;
                    a = f77_expr();
                    if (ex_ty != TY_CHAR) { f77_error("ACCESS= needs a CHARACTER value"); return; }
                    acc_addr = a; acc_lenv = ex_len;
                } else if (strcmp(kw, "FORM") == 0) {
                    int a;
                    a = f77_expr();
                    if (ex_ty != TY_CHAR) { f77_error("FORM= needs a CHARACTER value"); return; }
                    form_addr = a; form_lenv = ex_len;
                } else if (strcmp(kw, "BLANK") == 0) {
                    int a;
                    a = f77_expr();
                    if (ex_ty != TY_CHAR) { f77_error("BLANK= needs a CHARACTER value"); return; }
                    blank_addr = a; blank_lenv = ex_len;
                } else if (strcmp(kw, "RECL") == 0) {
                    recl_val = f77_expr();
                    recl_val = f77_cvt(recl_val, &ex_hi, ex_ty, TY_INT);
                } else if (strcmp(kw, "POSITION") == 0 || strcmp(kw, "ACTION") == 0 || strcmp(kw, "PAD") == 0 ||
                           strcmp(kw, "DELIM") == 0) {
                    int a; int w;
                    w = kw[0] == 'P' ? (kw[1] == 'O' ? 0 : 2) : kw[0] == 'A' ? 1 : 3;
                    a = f77_expr();
                    if (ex_ty != TY_CHAR) { f77_error("this OPEN specifier needs a CHARACTER value"); return; }
                    f9a[w] = a; f9l[w] = ex_len;
                } else if (strcmp(kw, "ERR") == 0) {
                    if (lx_t != T_ICON) { f77_error("ERR= needs a statement label"); return; }
                    err_label = lex_ival;
                    f77_tok();
                } else if (strcmp(kw, "IOSTAT") == 0) {
                    int ss;
                    if (lx_t != T_NAME) { f77_error("IOSTAT= needs a variable"); return; }
                    ss = f77_sym(lex_name);
                    f77_sstored[ss] = 1;
                    f77_tok();
                    if (f77_shi[ss] >= 0) hi_emit(HI_ADDI, HL_ADDR_TY, f77_shi[ss], -1, 0, NULL);
                    iostat_addr = f77_sval[ss];
                } else {
                    f77_error("unknown keyword in OPEN");
                    return;
                }
            } else if (!have_unit) {
                unit_val = f77_io_unit_after_name(kw);
                unit_val = f77_cvt(unit_val, &ex_hi, ex_ty, TY_INT);
                have_unit = 1;
            } else {
                f77_error("bad OPEN control list");
                return;
            }
        } else if (!have_unit) {
            unit_val = f77_expr(); f77_is_integer("a unit");
            unit_val = f77_cvt(unit_val, &ex_hi, ex_ty, TY_INT);
            have_unit = 1;
        } else {
            f77_error("bad OPEN control list");
            return;
        }
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
    if (lx_t != T_RP) { f77_error("expected ) after OPEN control list"); return; }
    f77_tok();
    if (!have_unit) { f77_error("OPEN needs a unit"); return; }

    if (f9a[0] >= 0 || f9a[1] >= 0 || f9a[2] >= 0 || f9a[3] >= 0) {
        int args[8]; int k;
        for (k = 0; k < 4; k++) {
            args[2 * k] = f9a[k] >= 0 ? f9a[k] : f77_iconst(0);
            args[2 * k + 1] = f9a[k] >= 0 ? f9l[k] : f77_iconst(0);
        }
        f77_call_i("f77_open_f90", 8, args);
    }
    /* f77_open(unit, file, flen, status, slen, access, alen, form, fmlen,
     *          blank, blen, recl, recoverable) -> 0 ok, 2 error */
    cb = h_ncarg;
    f77_carg(unit_val, 0);
    if (file_addr < 0) { file_addr = f77_iconst(0); file_lenv = f77_iconst(0); }
    f77_carg(file_addr, 0);
    f77_carg(file_lenv, 0);
    if (stat_addr < 0) { stat_addr = f77_iconst(0); stat_lenv = f77_iconst(0); }
    f77_carg(stat_addr, 0);
    f77_carg(stat_lenv, 0);
    if (acc_addr < 0) { acc_addr = f77_iconst(0); acc_lenv = f77_iconst(0); }
    f77_carg(acc_addr, 0);
    f77_carg(acc_lenv, 0);
    if (form_addr < 0) { form_addr = f77_iconst(0); form_lenv = f77_iconst(0); }
    f77_carg(form_addr, 0);
    f77_carg(form_lenv, 0);
    if (blank_addr < 0) { blank_addr = f77_iconst(0); blank_lenv = f77_iconst(0); }
    f77_carg(blank_addr, 0);
    f77_carg(blank_lenv, 0);
    if (recl_val < 0) recl_val = f77_iconst(0);
    f77_carg(recl_val, 0);
    f77_carg(f77_iconst((err_label >= 0 || iostat_addr >= 0) ? 1 : 0), 0);
    r = hi_emit(HI_CALL, TY_INT, -1, -1, 13, "f77_open");
    h_cbase[r] = cb; f77_dtf_after(r);
    if (iostat_addr >= 0) hi_emit(HI_STORE, TY_INT, iostat_addr, r, 0, NULL);
    if (err_label >= 0) {
        int b_cont; int c;
        b_cont = hir_new_block();
        c = hi_emit(HI_SNE, TY_INT, r, f77_iconst(0), 0, NULL);
        hi_emit(HI_BRC, TY_VOID, c, f77_label_blk(err_label), b_cont, NULL);
        f77_cur_blk_live = 0;
        f77_begin_blk(b_cont);
    }
}

/* INQUIRE (UNIT=u | FILE=f, specifier=var, ...).  The runtime looks the
 * unit or file up once (f77_inquire) and then fills each specifier
 * variable by code (f77_inq); the codes are the runtime's. */
static void f77_stmt_inquire(int skip) {
    int unit_val;
    int file_addr; int file_lenv;
    int err_label;
    int iostat_addr;
    int nspec;
    int spec_code[24]; int spec_addr[24]; int spec_len[24]; int spec_log[24];
    char kw[F77_MAX_NAME];
    int r;
    int i;
    int args[4];

    f77_scan_from(skip);
    unit_val = -1;
    file_addr = -1; file_lenv = -1;
    err_label = -1;
    iostat_addr = -1;
    nspec = 0;
    if (lx_t != T_LP) { f77_error("INQUIRE needs a control list"); return; }
    f77_tok();
    for (;;) {
        int code;
        if (lx_t != T_NAME) {
            /* the first item may be the unit without UNIT= (12.10.3) */
            if (nspec == 0 && unit_val < 0 && file_addr < 0 && err_label < 0 && iostat_addr < 0) {
                unit_val = f77_expr(); f77_is_integer("a unit");
                unit_val = f77_cvt(unit_val, &ex_hi, ex_ty, TY_INT);
                if (lx_t == T_COMMA) { f77_tok(); continue; }
                break;
            }
            f77_error("INQUIRE needs keyword=value items");
            return;
        }
        strcpy(kw, lex_name);
        f77_tok();
        if (lx_t != T_ASSIGN) {
            if (nspec == 0 && unit_val < 0 && file_addr < 0 && err_label < 0 && iostat_addr < 0) {
                /* a positional unit that is a name, as OPEN takes it */
                unit_val = f77_io_unit_after_name(kw);
                unit_val = f77_cvt(unit_val, &ex_hi, ex_ty, TY_INT);
                if (lx_t == T_COMMA) { f77_tok(); continue; }
                break;
            }
            f77_error("INQUIRE needs keyword=value items");
            return;
        }
        f77_tok();
        code = 0;
        if (strcmp(kw, "UNIT") == 0) {
            unit_val = f77_expr(); f77_is_integer("a unit");
            unit_val = f77_cvt(unit_val, &ex_hi, ex_ty, TY_INT);
        } else if (strcmp(kw, "FILE") == 0) {
            file_addr = f77_expr();
            if (ex_ty != TY_CHAR) { f77_error("FILE= needs a CHARACTER value"); return; }
            file_lenv = ex_len;
        } else if (strcmp(kw, "ERR") == 0) {
            if (lx_t != T_ICON) { f77_error("ERR= needs a statement label"); return; }
            err_label = lex_ival;
            f77_tok();
        } else if (strcmp(kw, "IOSTAT") == 0) {
            int ty;
            iostat_addr = f77_rd_target(&ty);
        }
        else if (strcmp(kw, "EXIST") == 0) code = 1;
        else if (strcmp(kw, "OPENED") == 0) code = 2;
        else if (strcmp(kw, "NUMBER") == 0) code = 3;
        else if (strcmp(kw, "NAMED") == 0) code = 4;
        else if (strcmp(kw, "NAME") == 0) code = 5;
        else if (strcmp(kw, "ACCESS") == 0) code = 6;
        else if (strcmp(kw, "SEQUENTIAL") == 0) code = 7;
        else if (strcmp(kw, "DIRECT") == 0) code = 8;
        else if (strcmp(kw, "FORM") == 0) code = 9;
        else if (strcmp(kw, "FORMATTED") == 0) code = 10;
        else if (strcmp(kw, "UNFORMATTED") == 0) code = 11;
        else if (strcmp(kw, "RECL") == 0) code = 12;
        else if (strcmp(kw, "NEXTREC") == 0) code = 13;
        else if (strcmp(kw, "BLANK") == 0) code = 14;
        else if (strcmp(kw, "ACTION") == 0) code = 15;       /* Fortran 90's */
        else if (strcmp(kw, "POSITION") == 0) code = 16;
        else if (strcmp(kw, "READ") == 0) code = 17;
        else if (strcmp(kw, "WRITE") == 0) code = 18;
        else if (strcmp(kw, "READWRITE") == 0) code = 19;
        else if (strcmp(kw, "DELIM") == 0) code = 20;
        else if (strcmp(kw, "PAD") == 0) code = 21;
        else if (strcmp(kw, "IOLENGTH") == 0) {
            /* INQUIRE (IOLENGTH=n) list (F90 9.6.3): the bytes an
             * unformatted record of the list's items takes */
            int ty; int dst; int tot; int nonc;
            dst = f77_rd_target(&ty);
            if (ty != TY_INT) { f77_error("IOLENGTH= needs an INTEGER variable"); return; }
            if (lx_t != T_RP) { f77_error("INQUIRE (IOLENGTH=) has nothing else in its parentheses"); return; }
            f77_tok();
            tot = 0; nonc = 0;
            while (lx_t != T_EOF) {
                int s2;
                if (lx_t == T_NAME && (s2 = f77_sym_find(lex_name)) >= 0 && f77_srank[s2] > 0 &&
                    !((int)(lx_rte - lx_stmt) < lx_stmt_len && lx_stmt[lx_rte - lx_stmt] == '(')) {
                    if (f77_adjustable(s2) || f77_sassz[s2] || f77_salloc[s2] || f77_sashape[s2]) nonc = 1;
                    else tot = tot + f77_esize(s2) * f77_sym_nelem(s2);
                    f77_tok();
                } else {
                    f77_expr();
                    if (ex_ty == TY_CHAR) {
                        if (ex_clen < 0) nonc = 1; else tot = tot + ex_clen;
                    } else if (ex_ty == TY_DERIVED) tot = tot + f77_dt_size[ex_dt];
                    else tot = tot + f77_tysize(ex_ty);
                }
                if (lx_t != T_COMMA) break;
                f77_tok();
            }
            if (nonc) { f77_error("IOLENGTH of an item of no constant size is not supported"); return; }
            if (lx_t != T_EOF) { f77_error("unexpected text after the INQUIRE list"); return; }
            hi_emit(HI_STORE, TY_INT, dst, f77_iconst(tot), 0, NULL);
            return;
        }
        else { f77_error("unknown INQUIRE specifier"); return; }
        if (code > 0) {
            int ty;
            if (nspec >= 24) { f77_error("too many INQUIRE specifiers"); return; }
            spec_addr[nspec] = f77_rd_target(&ty);
            spec_len[nspec] = (ty == TY_CHAR) ? f77_rd_len : f77_iconst(0);
            spec_code[nspec] = code;
            spec_log[nspec] = (ty != TY_CHAR);
            nspec = nspec + 1;
        }
        if (lx_t == T_COMMA) { f77_tok(); continue; }
        break;
    }
    if (lx_t != T_RP) { f77_error("expected ) after INQUIRE list"); return; }
    f77_tok();
    if (unit_val < 0 && file_addr < 0) { f77_error("INQUIRE needs UNIT= or FILE="); return; }
    args[0] = (unit_val >= 0) ? unit_val : f77_iconst(-1);
    args[1] = (file_addr >= 0) ? file_addr : f77_iconst(0);
    args[2] = (file_addr >= 0) ? file_lenv : f77_iconst(0);
    r = f77_call_i("f77_inquire", 3, args);
    if (iostat_addr >= 0) hi_emit(HI_STORE, TY_INT, iostat_addr, r, 0, NULL);
    for (i = 0; i < nspec; i++) {
        args[0] = f77_iconst(spec_code[i]);
        args[1] = spec_addr[i];
        args[2] = spec_len[i];
        f77_call_i("f77_inq", 3, args);
    }
    if (err_label >= 0) {
        int b_cont; int c;
        b_cont = hir_new_block();
        c = hi_emit(HI_SNE, TY_INT, r, f77_iconst(0), 0, NULL);
        hi_emit(HI_BRC, TY_VOID, c, f77_label_blk(err_label), b_cont, NULL);
        f77_cur_blk_live = 0;
        f77_begin_blk(b_cont);
    }
}

/* CLOSE (unit [, STATUS='KEEP'|'DELETE']) */
static int f77_rd_target(int *tyo);
static void f77_stmt_close(int skip) {
    int unit_val;
    int have_unit;
    int stat_sidx; int stat_slen;
    char kw[F77_MAX_NAME];
    int cb;
    int r;
    int a;

    f77_scan_from(skip);
    have_unit = 0;
    unit_val = -1;
    stat_sidx = -1; stat_slen = 0;
    if (lx_t != T_LP) { f77_error("CLOSE needs a control list"); return; }
    f77_tok();
    for (;;) {
        if (lx_t == T_NAME) {
            strcpy(kw, lex_name);
            f77_tok();
            if (lx_t == T_ASSIGN) {
                f77_tok();
                if (strcmp(kw, "UNIT") == 0) {
                    unit_val = f77_expr(); f77_is_integer("a unit");
                    unit_val = f77_cvt(unit_val, &ex_hi, ex_ty, TY_INT);
                    have_unit = 1;
                } else if (strcmp(kw, "STATUS") == 0) {
                    if (lx_t != T_SCON) {
                        f77_error("STATUS= needs a character constant");
                        return;
                    }
                    stat_sidx = lex_sidx;
                    stat_slen = lex_slen;
                    f77_tok();
                } else if (strcmp(kw, "ERR") == 0) {
                    f77_tok();                  /* a CLOSE that fails stops the program */
                } else if (strcmp(kw, "IOSTAT") == 0) {
                    int ty; int ia;
                    ia = f77_rd_target(&ty);
                    hi_emit(HI_STORE, TY_INT, ia, f77_iconst(0), 0, NULL);
                } else {
                    f77_error("unknown keyword in CLOSE (UNIT= STATUS= ERR= IOSTAT= are taken)");
                    return;
                }
            } else if (!have_unit) {
                unit_val = f77_io_unit_after_name(kw);
                unit_val = f77_cvt(unit_val, &ex_hi, ex_ty, TY_INT);
                have_unit = 1;
            } else {
                f77_error("bad CLOSE control list");
                return;
            }
        } else if (!have_unit) {
            unit_val = f77_expr(); f77_is_integer("a unit");
            unit_val = f77_cvt(unit_val, &ex_hi, ex_ty, TY_INT);
            have_unit = 1;
        } else {
            f77_error("bad CLOSE control list");
            return;
        }
        if (lx_t != T_COMMA) break;
        f77_tok();
    }
    if (lx_t != T_RP) { f77_error("expected ) after CLOSE control list"); return; }
    f77_tok();
    if (!have_unit) { f77_error("CLOSE needs a unit"); return; }

    cb = h_ncarg;
    f77_carg(unit_val, 0);
    if (stat_sidx >= 0) a = hi_emit(HI_SADDR, HL_ADDR_TY, -1, -1, stat_sidx, NULL);
    else a = f77_iconst(0);
    f77_carg(a, 0);
    f77_carg(f77_iconst(stat_slen), 0);
    r = hi_emit(HI_CALL, TY_INT, -1, -1, 3, "f77_close");
    h_cbase[r] = cb; f77_dtf_after(r);
}

/* REWIND, BACKSPACE, ENDFILE (F77 12.10.4): u, or (u) with UNIT= ERR=
 * and IOSTAT=.  None of them fails here that does not stop the program,
 * so IOSTAT= is 0 and ERR= is never taken.  (BACKSPACE and ENDFILE took
 * the unit alone.) */
static int f77_rd_target(int *tyo);
static void f77_stmt_position(int skip, char *what, char *fn) {
    int unit_val;
    char m[F77_MAX_NAME + 64];
    f77_scan_from(skip);
    if (lx_t == T_LP) {
        unit_val = -1;
        f77_tok();
        for (;;) {
            if (lx_t == T_NAME && (int)(lx_rte - lx_stmt) < lx_stmt_len &&
                f77_eq_is_assign((int)(lx_rte - lx_stmt))) {
                char kw[F77_MAX_NAME];
                strcpy(kw, lex_name);
                f77_tok();
                f77_tok();
                if (strcmp(kw, "UNIT") == 0) {
                    unit_val = f77_expr(); f77_is_integer("a unit"); unit_val = f77_cvt(unit_val, &ex_hi, ex_ty, TY_INT);
                } else if (strcmp(kw, "ERR") == 0) {
                    f77_tok();
                } else if (strcmp(kw, "IOSTAT") == 0) {
                    int ty; int a;
                    a = f77_rd_target(&ty);
                    hi_emit(HI_STORE, TY_INT, a, f77_iconst(0), 0, NULL);
                } else { sprintf(m, "unknown keyword in %s", what); f77_error(m); return; }
            } else {
                unit_val = f77_expr(); f77_is_integer("a unit"); unit_val = f77_cvt(unit_val, &ex_hi, ex_ty, TY_INT);
            }
            if (lx_t == T_COMMA) { f77_tok(); continue; }
            break;
        }
        if (lx_t != T_RP) { sprintf(m, "expected ) after %s unit", what); f77_error(m); return; }
        f77_tok();
        if (unit_val < 0) { sprintf(m, "%s needs a unit", what); f77_error(m); return; }
    } else {
        unit_val = f77_expr(); f77_is_integer("a unit");
        unit_val = f77_cvt(unit_val, &ex_hi, ex_ty, TY_INT);
    }
    f77_call_i(fn, 1, &unit_val);
}

/* Is this statement part of the declaration part (so the scalar dummy
 * copies must not be emitted yet)? */
static int f77_stmt_is_declaration(int cls) {
    if (cls != S_KEYWORD) return 0;
    if (f77_starts("INTEGER")) return 1;
    if (f77_starts("REAL")) return 1;
    if (f77_starts("DOUBLEPRECISION")) return 1;
    if (f77_starts("DOUBLECOMPLEX")) return 1;
    if (f77_starts("LOGICAL")) return 1;
    if (f77_starts("CHARACTER")) return 1;
    if (f77_starts("COMPLEX")) return 1;
    if (f77_starts("DIMENSION")) return 1;
    if (f77_starts("COMMON")) return 1;
    if (f77_starts("EQUIVALENCE")) return 1;
    if (f77_starts("BLOCKDATA")) return 1;
    if (f77_starts("EXTERNAL")) return 1;
    if (f77_starts("INTRINSIC")) return 1;
    if (f77_starts("NAMELIST")) return 1;
    if (f77_starts("SAVE")) return 1;
    if (f77_starts("DATA")) return 1;
    if (f77_starts("PARAMETER")) return 1;
    if (f77_starts("IMPLICIT")) return 1;
    if (f77_starts("FORMAT")) return 1;
    if (f77_starts("PROGRAM")) return 1;
    if (f77_starts("SUBROUTINE")) return 1;
    if (f77_unit_header_ty() >= 0) return 1;
    /* Fortran 90's specification statements */
    if (f77_starts("USE")) return 1;
    if (f77_starts("INTERFACE")) return 1;
    if (f77_starts("ENDINTERFACE")) return 1;
    if (f77_starts("MODULEPROCEDURE")) return 1;
    if (f77_starts("MODULE")) return 1;
    if (f77_starts("PUBLIC")) return 1;
    if (f77_starts("PRIVATE")) return 1;
    if (f77_starts("OPTIONAL")) return 1;
    if (f77_starts("ALLOCATABLE") || f77_starts("INTENT(")) return 1;
    if (f77_starts("TYPE")) return 1;                /* a definition, TYPE(name) a declaration */
    if (f77_starts("POINTER") || f77_starts("TARGET")) return 1;
    if (f77_starts("ENDTYPE") || f77_starts("SEQUENCE")) return 1;
    return 0;
}

/* --- derived types (Fortran 90 4.4, milestone 5) ----------------------
 *
 * A designator -- A%B, A(I)%B(J)%C, X%S(2:3) -- is compiled where it is
 * parsed: its address computed from its base's, the components' offsets
 * added, and the last component made a temporary by-reference symbol of
 * its own type and shape (f77_dt_desig), so that everything after it --
 * subscripts, substrings, sections, an actual argument's address, an
 * I/O item -- is what it is for any variable.  The temporaries come from
 * a pool reused by each statement (f77_dtt_get). */
static int f77_dtt_pool[256];
static int f77_dtt_n;
static int f77_dtt_used;
static int f77_dtt_get(void) {
    int t;
    if (f77_dtt_used < f77_dtt_n) t = f77_dtt_pool[f77_dtt_used];
    else {
        t = f77_sym_temp(TY_INT);
        if (f77_dtt_n < 256) f77_dtt_pool[f77_dtt_n++] = t;
    }
    f77_dtt_used = f77_dtt_used + 1;
    strcpy(f77_sname[t], "%D");
    return t;
}

/* A temporary symbol for component c at address addr. */
static int f77_dt_temp_comp(int c, int addr) {
    int t; int k;
    t = f77_dtt_get();
    f77_sty[t] = f77_dc_ty[c];
    f77_slog[t] = f77_dc_log[c];
    f77_snar[t] = (signed char)f77_dc_nar[c];
    f77_slen[t] = f77_dc_ty[c] == TY_CHAR ? f77_dc_len[c] : 1;
    f77_slenv[t] = -1;
    f77_sdt[t] = f77_dc_dt[c];
    f77_srank[t] = f77_dc_rank[c];
    for (k = 0; k < F77_MAX_RANK; k++) {
        f77_slo[t][k] = k < f77_dc_rank[c] ? f77_dc_lo[c][k] : 1;
        f77_sext[t][k] = k < f77_dc_rank[c] ? f77_dc_ext[c][k] : 1;
        f77_slov[t][k] = -1; f77_sextv[t][k] = -1;
    }
    f77_sarg[t] = 1;                  /* storage by address: the structure's */
    f77_sval[t] = addr;
    f77_shi[t] = -1; f77_scom[t] = 0; f77_ssaved[t] = 0; f77_sgidx[t] = -1; f77_sgoff[t] = 0;
    f77_sparam[t] = 0; f77_styped[t] = 1; f77_sstored[t] = 1;   /* never read-only: other names reach it */
    f77_sexternal[t] = 0; f77_sauto[t] = 0; f77_slenx[t] = 0; f77_slink[t] = NULL; f77_sme[t] = -1; f77_sassoc[t] = 0;
    f77_sopt[t] = 0; f77_shost[t] = 0; f77_salloc[t] = 0; f77_sashape[t] = 0; f77_shidden[t] = 0;
    f77_sassz[t] = 0; f77_sintrinsic[t] = 0; f77_spstr[t] = -1;
    f77_sptr[t] = f77_dc_ptr[c] != 0; f77_starg[t] = 0;
    f77_scalc[t] = f77_dc_ptr[c] == 2; f77_sintout[t] = 0; f77_sdeclared[t] = 0; f77_sparr[t] = 0;
    if (f77_dc_ptr[c] && f77_dc_rank[c] > 0) f77_sashape[t] = 1;     /* a pointer array: its descriptor */
    /* a slot or descriptor of its own address, even at offset 0: the
     * guard (f77_desc_guard) reads every use of it, and the structure's
     * own address has others */
    if (f77_dc_ptr[c]) f77_sval[t] = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 0, NULL);
    return t;
}

/* A scalar pointer's target, at this reference: a temporary symbol of
 * its type, by reference at the address its slot holds now. */
static int f77_alias_at(int s, int addr);
static int f77_ptr_deref(int s) {
    return f77_alias_at(s, hi_emit(HI_LOAD, HL_ADDR_TY, hi_emit(HI_ADDI, HL_ADDR_TY, f77_sval[s], -1, 0, NULL), -1, 0, NULL));
}
/* A scalar of s's type by reference at addr, under no name: a pointer's
 * target, or the copy a FORALL's assignment stores to. */
static int f77_alias_at(int s, int addr) {
    int t;
    t = f77_dtt_get();
    f77_sty[t] = f77_sty[s]; f77_slog[t] = f77_slog[s]; f77_snar[t] = f77_snar[s];
    f77_slen[t] = f77_slen[s]; f77_slenv[t] = f77_slenv[s]; f77_sdt[t] = f77_sdt[s];
    f77_srank[t] = 0;
    f77_sarg[t] = 1;
    f77_sval[t] = addr;
    f77_shi[t] = -1; f77_scom[t] = 0; f77_ssaved[t] = 0; f77_sgidx[t] = -1; f77_sgoff[t] = 0;
    f77_sparam[t] = 0; f77_styped[t] = 1; f77_sstored[t] = 1;
    f77_sexternal[t] = 0; f77_sauto[t] = 0; f77_slenx[t] = 0; f77_slink[t] = NULL; f77_sme[t] = -1; f77_sassoc[t] = 0;
    f77_sopt[t] = 0; f77_shost[t] = 0; f77_salloc[t] = 0; f77_sashape[t] = 0; f77_shidden[t] = 0;
    f77_sassz[t] = 0; f77_sintrinsic[t] = 0; f77_spstr[t] = -1; f77_sptr[t] = 0; f77_starg[t] = 0;
    return t;
}

/* Are type dt's components out of reach here: PRIVATE in its definition
 * (F90 4.4.1), and this unit outside the module that defines it?  Said. */
static int f77_dt_hidden(int dt) {
    int u;
    char m[F77_MAX_NAME * 2 + 64];
    if (!(f77_dt_seq[dt] & 2) || !f77_dt_mod[dt][0] || f77_inline_depth != 0) return 0;
    for (u = f77_cur_unit; u >= 0; u = f77_uhost[u])
        if (f77_ukind[u] == F77_UNIT_MODULE && strcmp(f77_uname[u], f77_dt_mod[dt]) == 0) return 0;
    sprintf(m, "the components of %s are PRIVATE to the module %s", f77_dt_name[dt], f77_dt_mod[dt]);
    f77_error(m);
    return 1;
}

/* A structure in COMMON or EQUIVALENCE is of a SEQUENCE type (F90
 * 5.5.1, 5.5.2): its components' order is then its storage's.  Said;
 * 0 if not.  A type declared after the statement is not seen. */
static int f77_seq_ok(int s, char *what) {
    char m[F77_MAX_NAME * 2 + 64];
    if (f77_sty[s] != TY_DERIVED || f77_sdt[s] < 0 || (f77_dt_seq[f77_sdt[s]] & 1) || f77_inline_depth != 0) return 1;
    sprintf(m, "%s is of the type %s, which needs SEQUENCE to be in %s", f77_sname[s], f77_dt_name[f77_sdt[s]], what);
    f77_error(m);
    return 0;
}

/* Component nm of type dt: its index, or -1 (said). */
static int f77_dt_comp(int dt, char *nm) {
    int c;
    if (dt < 0) return -1;              /* a type an earlier error left unknown */
    if (f77_dt_hidden(dt)) return -1;
    for (c = f77_dt_c0[dt]; c < f77_dt_c0[dt] + f77_dt_nc[dt]; c++)
        if (strcmp(f77_dc_name[c], nm) == 0) return c;
    {
        char m[F77_MAX_NAME * 2 + 40];
        sprintf(m, "the type %s has no component %s", f77_dt_name[dt], nm);
        f77_error(m);
    }
    return -1;
}

/* Is the scanner, just past a name, at a designator's % -- after the
 * name or after its parenthesised subscripts? */
static int f77_desig_follows(void) {
    int e;
    if (lx_t == T_PCT) return 1;
    if (lx_t != T_LP) return 0;
    e = f77_match_paren((int)(lx_rts - lx_stmt));
    return e < lx_stmt_len && lx_stmt[e] == '%';
}

/* The designator whose base, derived-type symbol s, was just scanned:
 * its last component as a temporary symbol, the scanner after that
 * component's name (its own subscripts or substring the caller's). */
static int f77_dt_array_desig(int s);
static int f77_dt_desig(int s) {
    int addr; int dt; int c;
    if (f77_srank[s] > 0) {
        if (lx_t != T_LP || f77_paren_has_colon()) return f77_dt_array_desig(s);
        f77_tok();
        addr = f77_subscript_addr(s);
    } else addr = f77_sval[s];
    dt = f77_sdt[s];
    for (;;) {
        if (lx_t != T_PCT) { f77_error("expected % and a component"); return s; }
        f77_tok();
        if (lx_t != T_NAME) { f77_error("expected a component's name after %"); return s; }
        c = f77_dt_comp(dt, lex_name);
        if (c < 0) { lx_t = T_EOF; return s; }
        f77_tok();
        if (f77_dc_off[c]) addr = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, f77_dc_off[c], NULL);
        if (f77_dc_dt[c] >= 0 && f77_desig_follows()) {
            /* a structure on the way to another component (a POINTER's
             * target, followed) */
            if (f77_dc_ptr[c] && f77_dc_rank[c] == 0) {
                addr = hi_emit(HI_LOAD, HL_ADDR_TY, addr, -1, 0, NULL);
                if (lx_t == T_LP) { f77_error("a scalar component has no subscripts"); return s; }
                dt = f77_dc_dt[c];
                continue;
            }
            if (f77_dc_rank[c] > 0) {
                int t;
                if (lx_t != T_LP || f77_paren_has_colon()) {
                    f77_error("a component of an array of structures, an array itself, is not supported yet");
                    lx_t = T_EOF;
                    return s;
                }
                t = f77_dt_temp_comp(c, addr);
                f77_tok();
                addr = f77_subscript_addr(t);
            } else if (lx_t == T_LP) { f77_error("a scalar component has no subscripts"); return s; }
            dt = f77_dc_dt[c];
            continue;
        }
        return f77_dt_temp_comp(c, addr);
    }
}

/* A designator over an array of structures, or a section of one -- A%X,
 * A(2:5)%P%Y, A(:)%V(3) -- the scanner at what follows A: a hidden array
 * over the components, its descriptor the structures' with their
 * strides multiplied by the type's size over the component's (which must
 * divide it).  Every part after A is scalar (F90 6.1.2). */
static int f77_dt_array_desig(int s) {
    int aa; int nt; int saved; int d; int base; int k; int dt; int c; int ratio; int h; int t;
    int ext[F77_MAX_RANK];
    saved = f77_naa;
    if (lx_t == T_LP) {
        f77_tok();
        f77_aa_section(s);
        aa = f77_act_aa;
    } else aa = f77_aa_new(s);
    if (aa < 0) { f77_naa = saved; return s; }
    nt = 0;
    for (k = 0; k < f77_srank[s]; k++) if (!f77_aa_sec[aa] || f77_aa_trip[aa][k]) nt = nt + 1;
    d = f77_aa_desc(aa, nt);
    f77_naa = saved;
    /* the components: an offset from each structure (an assumed-shape
     * array's own descriptor is read through an ADDI, as its guard asks) */
    base = hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, d, -1, 0, NULL), -1, 0, NULL);
    dt = f77_sdt[s];
    t = -1;
    for (;;) {
        if (lx_t != T_PCT) { f77_error("expected % and a component"); return s; }
        f77_tok();
        if (lx_t != T_NAME) { f77_error("expected a component's name after %"); return s; }
        c = f77_dt_comp(dt, lex_name);
        if (c < 0) { lx_t = T_EOF; return s; }
        f77_tok();
        if (f77_dc_ptr[c]) {
            f77_error("a POINTER component of an array of structures, an array of pointers, is not supported");
            lx_t = T_EOF;
            return s;
        }
        if (f77_dc_off[c]) base = hi_emit(HI_ADDI, HL_ADDR_TY, base, -1, f77_dc_off[c], NULL);
        t = f77_dt_temp_comp(c, base);
        if (f77_dc_rank[c] > 0) {
            if (lx_t != T_LP || f77_paren_has_colon()) {
                f77_error("an array of arrays: only one part of a designator is an array (F90 6.1.2)");
                lx_t = T_EOF;
                return s;
            }
            f77_tok();
            base = f77_subscript_addr(t);
            f77_srank[t] = 0;
        }
        if (f77_dc_dt[c] >= 0 && f77_desig_follows()) { dt = f77_dc_dt[c]; continue; }
        break;
    }
    if (lx_t == T_LP && f77_sty[t] == TY_CHAR) {
        f77_error("substrings of components of an array of structures are not supported yet");
        lx_t = T_EOF;
        return s;
    }
    k = f77_esize(t);
    if (k <= 0 || f77_dt_size[f77_sdt[s]] % k != 0) {
        f77_error("a component of an array of structures whose size does not divide the structure's is not supported yet");
        return s;
    }
    ratio = f77_dt_size[f77_sdt[s]] / k;
    /* its descriptor: the structures', the base the first component's,
     * the strides in its elements */
    {
        int d2;
        d2 = f77_char_temp(4 + 8 * nt);
        hi_emit(HI_STORE, TY_INT, d2, base, 0, NULL);
        for (k = 0; k < nt; k++) {
            ext[k] = hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, d, -1, 4 + 8 * k, NULL), -1, 0, NULL);
            hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, d2, -1, 4 + 8 * k, NULL), ext[k], 0, NULL);
            hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, d2, -1, 8 + 8 * k, NULL),
                    hi_emit(HI_MUL, TY_INT, hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, d, -1, 8 + 8 * k, NULL), -1, 0, NULL),
                            f77_iconst(ratio), 0, NULL), 0, NULL);
        }
        h = f77_hidden_array(f77_sty[t], f77_slog[t], f77_snar[t], nt, d2);
    }
    f77_char_like(h, t);
    f77_sdt[h] = f77_sdt[t];
    if (f77_aa_sec[aa]) { int j; j = 0; for (k = 0; k < f77_srank[s]; k++) if (f77_aa_trip[aa][k]) ext[j++] = f77_aa_ext[aa][k]; }
    else for (k = 0; k < nt; k++) { int lo; int hi; f77_dim_bounds(s, k, &lo, &hi); ext[k] = hi >= 0 ? f77_extent(lo, hi, f77_iconst(1)) : f77_iconst(-1); }
    f77_hid_note_ext(h, nt, ext);
    return h;
}

/* A derived-type symbol's value, the scanner after its name: the whole
 * scalar or an element, as an address (ex_ty TY_DERIVED, ex_dt). */
static int f77_dt_value(int s) {
    int addr;
    if (f77_srank[s] > 0) {
        if (lx_t != T_LP || f77_paren_has_colon()) {
            f77_error("an array of structures in an expression is not supported yet");
            ex_ty = TY_INT; ex_hi = -1;
            return f77_iconst(0);
        }
        f77_tok();
        addr = f77_subscript_addr(s);
    } else addr = f77_sval[s];
    ex_ty = TY_DERIVED; ex_dt = f77_sdt[s]; ex_hi = -1; ex_log = 0;
    return f77_dcx_mark(hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 0, NULL));
}

/* Store a value of type vty (ex_* as f77_expr left them, vlen a
 * CHARACTER's length) to temporary symbol t's storage at addr, as
 * assignment converts it. */
static int f77_dt_store(int t, int addr, int v, int vty, int vhi, int vlen, int vdt) {
    int ty;
    ty = f77_sty[t];
    if (ty == TY_DERIVED) {
        if (vty != TY_DERIVED || vdt != f77_sdt[t]) { f77_error("a value of another type for a structure"); return 0; }
        f77_copy_n(addr, f77_dcx_arg(v), f77_iconst(f77_dt_size[f77_sdt[t]]));
        return 1;
    }
    if (ty == TY_CHAR) {
        if (vty != TY_CHAR) { f77_error("a CHARACTER component needs a CHARACTER value"); return 0; }
        f77_char_assign(addr, f77_iconst(f77_slen[t]), v, vlen);
        return 1;
    }
    if (vty == TY_CHAR || vty == TY_DERIVED) { f77_error("a value of another type for a component"); return 0; }
    v = f77_cvt(v, &vhi, vty, ty);
    f77_store_at(addr, f77_mty(t), v, ty, vhi);
    return 1;
}

/* A structure constructor, type dt, the scanner at its '(' (F90 4.4.4):
 * its components' values in order, each converted as assignment does,
 * an array component's from an array expression or a scalar, into a
 * frame temporary -- its address. */
static int f77_dt_construct(int dt) {
    F77Args A;
    int tmp; int k; int mk;
    f77_tok();
    if (!f77_intr_args(&A)) return f77_iconst(0);
    tmp = f77_char_temp(f77_dt_size[dt]);
    if (f77_dt_hidden(dt)) {           /* F90 4.4.4: none outside the module */
        f77_scan_from(A.end);
        ex_ty = TY_DERIVED; ex_dt = dt; ex_hi = -1;
        return f77_dcx_mark(hi_emit(HI_ADDI, HL_ADDR_TY, tmp, -1, 0, NULL));
    }
    if (f77_dt_nalloc(dt) != 0) {
        char m[F77_MAX_NAME + 80];
        sprintf(m, "a structure constructor of %s, a type with ALLOCATABLE components, is not supported", f77_dt_name[dt]);
        f77_error(m);
        f77_scan_from(A.end);
        ex_ty = TY_DERIVED; ex_dt = dt; ex_hi = -1;
        return f77_dcx_mark(hi_emit(HI_ADDI, HL_ADDR_TY, tmp, -1, 0, NULL));
    }
    if (A.n != f77_dt_nc[dt]) {
        char m[F77_MAX_NAME + 80];
        sprintf(m, "the structure constructor %s needs %d values", f77_dt_name[dt], f77_dt_nc[dt]);
        f77_error(m);
        f77_scan_from(A.end);
        ex_ty = TY_DERIVED; ex_dt = dt; ex_hi = -1;
        return f77_dcx_mark(hi_emit(HI_ADDI, HL_ADDR_TY, tmp, -1, 0, NULL));
    }
    mk = f77_tfree_mark();
    for (k = 0; k < A.n; k++) {
        int c; int t; int caddr; int at; int v;
        c = f77_dt_c0[dt] + k;
        if (A.kw[k][0]) { f77_error("a keyword in a structure constructor is Fortran 2003's"); break; }
        caddr = f77_dc_off[c] ? hi_emit(HI_ADDI, HL_ADDR_TY, tmp, -1, f77_dc_off[c], NULL) : tmp;
        t = f77_dt_temp_comp(c, caddr);
        if (f77_dc_ptr[c]) {
            /* a POINTER component: associated with its value, a target
             * (F90 4.4.4), as => would */
            int nerr0;
            nerr0 = f77_nerr;
            f77_scan_from(A.from[k]);
            f77_ptr_assign_rhs(t);
            if (f77_nerr == nerr0 && (lx_t == T_EOF ? lx_stmt_len : (int)(lx_rts - lx_stmt)) != A.to[k])
                f77_error("a POINTER component's value in a structure constructor is a target");
            continue;
        }
        if (f77_dc_rank[c] == 0) {
            v = f77_expr_at(A.from[k], A.to[k]);
            if (!f77_dt_store(t, caddr, v, ex_ty, ex_hi, ex_len, ex_dt)) break;
            continue;
        }
        {
            /* an array component: element by element, from an array
             * expression's elements in array element order, or a scalar */
            int n; int h; int esz; int sty; int sdt;
            F77Loop lp;
            n = 1;
            for (at = 0; at < f77_dc_rank[c]; at++) n = n * f77_dc_ext[c][at];
            esz = f77_esize(t);
            h = -1;
            if (f77_aex_first(A.from[k], A.to[k], &at) >= 0) {
                int e;
                h = f77_av_operand(A.from[k], A.to[k]);
                if (h < 0) break;
                if (f77_hconst(f77_hid_size(h), &e) && e != n) { f77_error("an array component's value has another number of elements"); break; }
                sty = f77_sty[h]; sdt = f77_sdt[h];
                v = -1;
            } else {
                v = f77_expr_at(A.from[k], A.to[k]);
                sty = ex_ty; sdt = ex_dt;
            }
            {
                int vhi; int vlen;
                vhi = ex_hi; vlen = ex_len;
                f77_loop_begin(&lp, f77_iconst(0), f77_iconst(n - 1), f77_iconst(1));
                {
                    int p; int dst; int x;
                    p = hi_emit(HI_LOAD, TY_INT, lp.idx, -1, 0, NULL);
                    dst = hi_emit(HI_ADD, HL_ADDR_TY, caddr, hi_emit(HI_MUL, TY_INT, p, f77_iconst(esz), 0, NULL), 0, NULL);
                    if (h >= 0) {
                        x = f77_hid_elem_p(h, p);
                        if (sty == TY_CHAR) vlen = f77_esize_v(h);
                        else if (sty != TY_DERIVED) { x = f77_load_at(x, f77_mty(h)); vhi = ex_hi; }
                    } else x = v;
                    f77_dt_store(t, dst, x, sty, vhi, vlen, sdt);
                }
                f77_loop_end(&lp);
            }
        }
    }
    f77_tfree_to(mk);
    f77_scan_from(A.end);
    ex_ty = TY_DERIVED; ex_dt = dt; ex_hi = -1; ex_log = 0;
    return f77_dcx_mark(hi_emit(HI_ADDI, HL_ADDR_TY, tmp, -1, 0, NULL));
}

/* A structure in an I/O list, at addr: its components in order (F90
 * 9.4.2), an array component's elements in array element order. */
static void f77_io_elem(int s, int addr);
static void f77_io_derived(int addr, int dt) {
    int c;
    if (dt < 0) return;                 /* a type an earlier error left unknown */
    addr = f77_dcx_arg(addr);              /* an alias: a value's address may reach calls so */
    for (c = f77_dt_c0[dt]; c < f77_dt_c0[dt] + f77_dt_nc[dt]; c++)
        if (f77_dc_ptr[c]) { f77_error("a structure with a POINTER or ALLOCATABLE component is no I/O item (F90 9.4.2)"); return; }
    for (c = f77_dt_c0[dt]; c < f77_dt_c0[dt] + f77_dt_nc[dt]; c++) {
        int caddr; int t; int n; int k;
        caddr = f77_dc_off[c] ? hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, f77_dc_off[c], NULL) : addr;
        t = f77_dt_temp_comp(c, caddr);
        n = 1;
        for (k = 0; k < f77_dc_rank[c]; k++) n = n * f77_dc_ext[c][k];
        f77_srank[t] = 0;                       /* its elements, one by one */
        if (f77_dc_rank[c] == 0) { f77_io_elem(t, caddr); continue; }
        {
            F77Loop lp;
            int p;
            f77_loop_begin(&lp, f77_iconst(0), f77_iconst(n - 1), f77_iconst(1));
            p = hi_emit(HI_LOAD, TY_INT, lp.idx, -1, 0, NULL);
            f77_io_elem(t, hi_emit(HI_ADD, HL_ADDR_TY, caddr, hi_emit(HI_MUL, TY_INT, p, f77_iconst(f77_esize(t)), 0, NULL), 0, NULL));
            f77_loop_end(&lp);
        }
    }
}

/* TYPE name ... END TYPE: a derived type's definition.  Its component
 * declarations go through the ordinary declaration code in a scope of
 * their own; at END TYPE the layout is taken from them -- each component
 * at its natural alignment -- and the scope dropped. */
static int f77_td_in;
static int f77_td_base; static int f77_td_scope; static int f77_td_frame; static int f77_td_seq;
static int f77_td_di0;          /* f77_di_n at TYPE: the components' initial values come after */
static char f77_td_name[F77_MAX_NAME];

/* Is the statement a derived type's definition's first: TYPE name, TYPE
 * :: name, TYPE, PUBLIC :: name -- not TYPE(name), a declaration? */
static int f77_is_typedef(void) {
    if (!f77_starts("TYPE") || lx_stmt_len <= 4 || lx_stmt[4] == '(') return 0;
    return f77_toplevel('=', 0) < 0;
}

static void f77_td_begin(void) {
    int i;
    i = 4;
    if (lx_stmt[i] == ',') {
        /* , PUBLIC or , PRIVATE :: -- the type's own accessibility */
        int pub;
        pub = strncmp(lx_stmt + i + 1, "PUBLIC::", 8) == 0;
        if (!pub && strncmp(lx_stmt + i + 1, "PRIVATE::", 9) != 0) { f77_error("a type's attribute is PUBLIC or PRIVATE"); return; }
        i = i + (pub ? 9 : 10);
        f77_scan_from(i);
        if (lx_t == T_NAME) f77_vis_note(lex_name, !pub);
    } else if (lx_stmt[i] == ':' && lx_stmt[i + 1] == ':') i = i + 2;
    f77_scan_from(i);
    if (lx_t != T_NAME) { f77_error("TYPE needs a name"); return; }
    if (f77_dt_find(lex_name) >= 0 && f77_dt_unit[f77_dt_find(lex_name)] == f77_cur_unit) {
        f77_error("a type of that name is defined already");
        return;
    }
    strcpy(f77_td_name, lex_name);
    f77_tok();
    f77_td_in = 1;
    f77_td_seq = 0;
    f77_td_base = f77_nsym;
    f77_td_scope = f77_scope_base;
    f77_td_frame = f77_frame;
    f77_td_di0 = f77_di_n;
    f77_scope_base = f77_nsym;
}

/* The default initialization of type dt (Fortran 95 4.4.1), as END TYPE
 * finds it: the images of its components that are structures of types
 * with one, then its own components' = value and => NULL() over them --
 * the DATA triples read since TYPE, each of a component's temporary
 * symbol.  f77_dt_dfl[dt] stays NULL when no component says anything. */
static void f77_td_image(int dt) {
    unsigned char *im;
    int c; int i; int k;
    im = NULL;
    for (c = f77_dt_c0[dt]; c < f77_dt_c0[dt] + f77_dt_nc[dt]; c++) {
        int cd; int ne;
        cd = f77_dc_dt[c];
        if (f77_dc_ty[c] != TY_DERIVED || f77_dc_ptr[c] || cd < 0 || !f77_dt_dfl[cd]) continue;
        if (!im) im = (unsigned char *)calloc((size_t)f77_dt_size[dt], 1);
        ne = 1;
        for (k = 0; k < f77_dc_rank[c]; k++) ne = ne * f77_dc_ext[c][k];
        for (k = 0; k < ne; k++)
            memcpy(im + f77_dc_off[c] + k * f77_dt_size[cd], f77_dt_dfl[cd], (size_t)f77_dt_size[cd]);
    }
    for (i = f77_td_di0; i < f77_di_n; i++) {
        int off; int sty; int snar; int esz;
        if (!im) im = (unsigned char *)calloc((size_t)f77_dt_size[dt], 1);
        esz = f77_di_place(i, &off, &sty, &snar);
        c = f77_dt_c0[dt] + (f77_di_sym[i] - f77_td_base);
        if (!f77_di_encode(i, im + f77_dc_off[c] + off, sty, snar, esz)) break;
    }
    f77_dt_dfl[dt] = im;
}

static void f77_td_close(void) {
    int dt; int sy; int off; int al;
    char *nm;
    nm = f77_name_tail(7);
    if (!nm) { f77_error("unexpected text after END TYPE"); nm = f77_td_name; }
    if (nm[0] && strcmp(nm, f77_td_name) != 0) f77_error("END TYPE names another type");
    f77_td_in = 0;
    if (f77_ndt >= F77_MAX_DT) { f77_error("too many derived types"); return; }
    dt = f77_ndt;
    strcpy(f77_dt_name[dt], f77_td_name);
    f77_dt_mod[dt][0] = 0;
    if (f77_ukind[f77_cur_unit] == F77_UNIT_MODULE) strcpy(f77_dt_mod[dt], f77_uname[f77_cur_unit]);
    f77_dt_c0[dt] = f77_ndc;
    f77_dt_nc[dt] = 0;
    f77_dt_seq[dt] = f77_td_seq;
    f77_dt_unit[dt] = f77_cur_unit;
    off = 0;
    al = 1;
    for (sy = f77_td_base; sy < f77_nsym; sy++) {
        int c; int k; int a; int ty;
        if (f77_ndc >= F77_MAX_DTC) { f77_error("too many components"); return; }
        c = f77_ndc;
        ty = f77_sty[sy];
        if (f77_slen[sy] < 0 && ty == TY_CHAR) { f77_error("a CHARACTER component's length is a constant"); return; }
        for (k = 0; k < f77_srank[sy] && !f77_sptr[sy] && !f77_salloc[sy]; k++)
            if (f77_sextv[sy][k] >= 0 || f77_slov[sy][k] >= 0 || f77_salloc[sy] || f77_sassz[sy]) {
                f77_error("a component's bounds are constants");
                return;
            }
        strcpy(f77_dc_name[c], f77_sname[sy]);
        f77_dc_ty[c] = ty; f77_dc_log[c] = f77_slog[sy]; f77_dc_nar[c] = f77_snar[sy];
        f77_dc_len[c] = f77_slen[sy]; f77_dc_dt[c] = ty == TY_DERIVED ? f77_sdt[sy] : -1;
        f77_dc_rank[c] = f77_srank[sy];
        f77_dc_ptr[c] = f77_sptr[sy] ? 1 : f77_salloc[sy] ? 2 : 0;
        if (ty == TY_DERIVED && f77_sdt[sy] == dt && !f77_sptr[sy]) { f77_error("a component of its own type is a POINTER"); return; }
        if (f77_salloc[sy] && ty == TY_DERIVED && f77_dt_nalloc(f77_sdt[sy]) != 0) {
            f77_error("an ALLOCATABLE component of a type with ALLOCATABLE components is not supported");
            return;
        }
        for (k = 0; k < f77_srank[sy]; k++) { f77_dc_lo[c][k] = f77_slo[sy][k]; f77_dc_ext[c][k] = f77_sext[sy][k]; }
        /* its natural alignment */
        if (f77_sptr[sy] || f77_salloc[sy]) a = 4;    /* a slot, or a descriptor */
        else if (ty == TY_DERIVED) a = f77_dt_align[f77_sdt[sy]];
        else if (ty == TY_CHAR) a = 1;
        else if (ty == TY_DOUBLE || ty == TY_DCPLX) a = 8;
        else if (f77_snar[sy]) a = f77_snar[sy];
        else a = 4;
        off = (off + a - 1) & ~(a - 1);
        f77_dc_off[c] = off;
        off = off + (f77_salloc[sy] ? 4 + 12 * f77_srank[sy] : f77_storage_bytes(sy));   /* a pointer array's descriptor */
        if (a > al) al = a;
        f77_ndc = f77_ndc + 1;
        f77_dt_nc[dt] = f77_dt_nc[dt] + 1;
    }
    if (f77_dt_nc[dt] == 0) f77_error("a derived type with no components");
    f77_dt_align[dt] = al;
    f77_dt_size[dt] = (off + al - 1) & ~(al - 1);
    if (f77_dt_size[dt] == 0) f77_dt_size[dt] = al;
    f77_dt_dfl[dt] = NULL; f77_dt_dflg[dt] = NULL;
    f77_td_image(dt);
    f77_ndt = f77_ndt + 1;
    /* the scope dropped, the unit's own back */
    f77_nsym = f77_td_base;
    f77_scope_base = f77_td_scope;
    f77_frame = f77_td_frame;
    f77_dt_see(dt);
}

/* END TYPE: the type made, and its components' initial values -- the
 * type's now, no variable's DATA -- dropped. */
static void f77_td_end(void) {
    f77_td_close();
    f77_di_n = f77_td_di0;
}

/* A statement inside a type's definition: 1 when it was handled here,
 * 0 for a component's declaration (the ordinary code's). */
static int f77_td_stmt(int cls) {
    if (f77_starts("ENDTYPE") && (lx_stmt_len == 7 || f77_name_tail(7))) { f77_td_end(); lx_t = T_EOF; return 1; }
    if (lx_stmt_len == 8 && f77_starts("SEQUENCE")) { f77_td_seq |= 1; return 1; }
    if (lx_stmt_len == 7 && f77_starts("PRIVATE")) { f77_td_seq |= 2; return 1; }   /* the components' */
    if (cls == S_KEYWORD && (f77_starts("INTEGER") || f77_starts("REAL") || f77_starts("DOUBLEPRECISION") ||
                             f77_starts("DOUBLECOMPLEX") || f77_starts("COMPLEX") || f77_starts("LOGICAL") ||
                             f77_starts("CHARACTER") || f77_starts("TYPE("))) {
        return 0;
    }
    f77_error("a derived type's definition holds component declarations only");
    lx_t = T_EOF;
    return 1;
}

/* v, and the n dimensions of the descriptors at p and q the same: each
 * extent, none of them zero (F95 13.14.13), and each stride -- where the
 * extent is above 1; a dimension of one element has no stride to compare
 * (P => A(2:1:-2, ...) is A(2:2, ...) there). */
static int f77_assoc_dims(int v, int p, int q, int n) {
    int k;
    for (k = 0; k < n; k++) {
        int e1; int e2; int s1; int s2; int same;
        e1 = hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, p, -1, 4 + 8 * k, NULL), -1, 0, NULL);
        e2 = hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, q, -1, 4 + 8 * k, NULL), -1, 0, NULL);
        s1 = hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, p, -1, 8 + 8 * k, NULL), -1, 0, NULL);
        s2 = hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, q, -1, 8 + 8 * k, NULL), -1, 0, NULL);
        v = hi_emit(HI_AND, TY_INT, v, hi_emit(HI_SEQ, TY_INT, e1, e2, 0, NULL), 0, NULL);
        v = hi_emit(HI_AND, TY_INT, v, hi_emit(HI_SNE, TY_INT, e2, f77_iconst(0), 0, NULL), 0, NULL);
        same = hi_emit(HI_OR, TY_INT, hi_emit(HI_SEQ, TY_INT, s1, s2, 0, NULL), hi_emit(HI_SEQ, TY_INT, e2, f77_iconst(1), 0, NULL), 0, NULL);
        v = hi_emit(HI_AND, TY_INT, v, same, 0, NULL);
    }
    return v;
}

/* ASSOCIATED(POINTER [, TARGET]) (F90 13.13.13): its slot (an array's
 * base) not null -- or, with TARGET, the address it holds TARGET's (an
 * array's base, extents and strides its, and no extent zero). */
static int f77_associated(void) {
    int ps; int v; int base;
    f77_tok();                                   /* the name */
    f77_tok();                                   /* ( */
    ps = f77_ptr_object();
    ex_ty = TY_INT; ex_hi = -1; ex_log = 1;
    if (ps < 0) { lx_t = T_EOF; return f77_iconst(0); }
    base = hi_emit(HI_LOAD, TY_INT, f77_ptr_slot(ps), -1, 0, NULL);
    v = hi_emit(HI_SNE, TY_INT, base, f77_iconst(0), 0, NULL);
    if (lx_t == T_COMMA) {
        int t; int ta; int k;
        f77_tok();
        if (lx_t == T_NAME && strcmp(lex_name, "TARGET") == 0 && lx_rp < lx_rpe && *lx_rp == '=') { f77_tok(); f77_tok(); }
        if (lx_t != T_NAME) { f77_error("ASSOCIATED's TARGET is a variable"); return f77_iconst(0); }
        t = f77_sym(lex_name);
        f77_tok();
        if (f77_sty[t] == TY_DERIVED && f77_desig_follows()) {
            if (f77_sptr[t] && f77_srank[t] == 0) t = f77_ptr_deref(t);
            t = f77_dt_desig(t);
            if (f77_scalc[t]) { f77_error("an ALLOCATABLE component is no POINTER"); return f77_iconst(0); }
        }
        if (f77_sptr[t] && lx_t != T_LP) {
            /* another pointer: the same target -- an array's base, and
             * each dimension's extent and stride */
            ta = hi_emit(HI_LOAD, TY_INT, f77_ptr_slot(t), -1, 0, NULL);
            v = hi_emit(HI_AND, TY_INT, v, hi_emit(HI_SEQ, TY_INT, base, ta, 0, NULL), 0, NULL);
            v = f77_assoc_dims(v, f77_ptr_slot(ps), f77_ptr_slot(t), f77_srank[ps] < f77_srank[t] ? f77_srank[ps] : f77_srank[t]);
        } else {
            if (f77_srank[t] > 0 && lx_t == T_LP && !f77_paren_has_colon()) { f77_tok(); ta = f77_subscript_addr(t); }
            else if (f77_srank[t] > 0 && f77_srank[ps] > 0) {
                /* an array or a section of one: its base, and each
                 * dimension's extent and stride, the pointer's */
                int aa; int nt; int d; int saved;
                saved = f77_naa;
                if (lx_t == T_LP) { f77_tok(); f77_aa_section(t); aa = f77_act_aa; }
                else aa = f77_aa_new(t);
                if (aa < 0) { f77_naa = saved; return f77_iconst(0); }
                nt = 0;
                for (k = 0; k < f77_srank[t]; k++) if (!f77_aa_sec[aa] || f77_aa_trip[aa][k]) nt = nt + 1;
                if (nt != f77_srank[ps]) { f77_error("ASSOCIATED's TARGET is of the pointer's rank"); f77_naa = saved; return f77_iconst(0); }
                d = hi_emit(HI_ADDI, HL_ADDR_TY, f77_aa_desc(aa, nt), -1, 0, NULL);   /* an assumed-shape array's own, maybe */
                f77_naa = saved;
                ta = hi_emit(HI_LOAD, TY_INT, d, -1, 0, NULL);
                v = hi_emit(HI_AND, TY_INT, v, hi_emit(HI_SEQ, TY_INT, base, ta, 0, NULL), 0, NULL);
                v = f77_assoc_dims(v, f77_ptr_slot(ps), d, nt);
                if (lx_t == T_RP) f77_tok(); else f77_error("expected ) after ASSOCIATED's arguments");
                ex_ty = TY_INT; ex_hi = -1; ex_log = 1;
                return v;
            }
            else ta = f77_salloc[t] ? f77_desc_base(t) : f77_sval[t];
            v = hi_emit(HI_AND, TY_INT, v, hi_emit(HI_SEQ, TY_INT, base, ta, 0, NULL), 0, NULL);
            for (k = 0; k < f77_srank[ps] && k < f77_srank[t]; k++) {
                int dl; int dh; int e1;
                f77_dim_bounds(t, k, &dl, &dh);
                e1 = hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, f77_ptr_slot(ps), -1, 4 + 8 * k, NULL), -1, 0, NULL);
                if (dh >= 0) v = hi_emit(HI_AND, TY_INT, v, hi_emit(HI_SEQ, TY_INT, e1, f77_extent(dl, dh, f77_iconst(1)), 0, NULL), 0, NULL);
            }
        }
    }
    if (lx_t == T_RP) f77_tok(); else f77_error("expected ) after ASSOCIATED's arguments");
    ex_ty = TY_INT; ex_hi = -1; ex_log = 1;
    return v;
}

/* Is the statement a pointer assignment -- an => at the top level? */
static int f77_is_ptrassign(void) {
    int i; int d;
    d = 0;
    for (i = 0; i + 1 < lx_stmt_len; i++) {
        if (lx_stmt[i] == '\'') { i = i + 1; while (i < lx_stmt_len && lx_stmt[i] != '\'') i = i + 1; continue; }
        if (lx_stmt[i] == '(') d = d + 1;
        else if (lx_stmt[i] == ')') d = d - 1;
        else if (d == 0 && lx_stmt[i] == ':' && lx_stmt[i + 1] == ':') return 0;    /* a declaration's => NULL() */
        else if (d == 0 && lx_stmt[i] == '=' && lx_stmt[i + 1] == '>') return 1;
    }
    return 0;
}

/* POINTER => target (F90 7.5.2): NULL(), another POINTER (its target), or
 * a TARGET -- a variable, an element, a designator, an array or a
 * section of one (its descriptor; a whole array's lower bounds, a
 * section's 1). */

static void f77_stmt_ptrassign(void) {
    int ps;
    f77_scan_from(0);
    ps = f77_ptr_object();
    if (ps < 0) { lx_t = T_EOF; return; }
    if (lx_t != T_ASSIGN) { f77_error("expected =>"); lx_t = T_EOF; return; }
    f77_tok();
    if (lx_t != T_GT) { f77_error("expected =>"); lx_t = T_EOF; return; }
    f77_tok();
    f77_ptr_assign_rhs(ps);
}

/* Pointer ps associated with the target at the scanner (=>'s right side,
 * or a structure constructor's value for a POINTER component). */
static void f77_ptr_assign_rhs(int ps) {
    int t; int base; int k; int tgt;
    if (lx_t == T_NAME && strcmp(lex_name, "NULL") == 0 && lx_rp < lx_rpe && *lx_rp == '(' && f77_sym_find("NULL") < 0) {
        /* NULL() (Fortran 95): disassociated */
        f77_tok(); f77_tok();
        if (lx_t != T_RP) { f77_error("NULL takes no argument here"); return; }
        f77_tok();
        hi_emit(HI_STORE, TY_INT, f77_ptr_slot(ps), f77_iconst(0), 0, NULL);
        return;
    }
    if (lx_t != T_NAME) { f77_error("a pointer's target is a variable"); lx_t = T_EOF; return; }
    t = f77_sym(lex_name);
    f77_tok();
    tgt = f77_starg[t] || f77_sptr[t];
    if (f77_sty[t] == TY_DERIVED && f77_desig_follows()) {
        if (f77_sptr[t] && f77_srank[t] == 0) { t = f77_ptr_deref(t); tgt = 1; }
        t = f77_dt_desig(t);
        if (f77_scalc[t]) { f77_error("a pointer to an ALLOCATABLE component is not supported"); lx_t = T_EOF; return; }
        tgt = tgt || f77_sptr[t];
    }
    if (!tgt) {
        char m[F77_MAX_NAME + 60];
        sprintf(m, "a pointer's target has the TARGET or POINTER attribute");
        f77_error(m);
        lx_t = T_EOF;
        return;
    }
    if (!f77_ptr_type_ok(ps, t)) { lx_t = T_EOF; return; }
    f77_sstored[t] = 1;
    if (f77_srank[ps] == 0) {
        if (f77_sptr[t] && f77_srank[t] == 0) base = hi_emit(HI_LOAD, HL_ADDR_TY, f77_ptr_slot(t), -1, 0, NULL);
        else if (f77_srank[t] > 0 && lx_t == T_LP && !f77_paren_has_colon()) { f77_tok(); base = f77_subscript_addr(t); }
        else if (f77_srank[t] > 0) { f77_error("a scalar pointer's target is a scalar"); return; }
        else {
            if (f77_shi[t] >= 0) hi_emit(HI_ADDI, HL_ADDR_TY, f77_shi[t], -1, 0, NULL);   /* both halves escape */
            base = f77_sval[t];
        }
        hi_emit(HI_STORE, TY_INT, f77_ptr_slot(ps), base, 0, NULL);
        return;
    }
    {
        int ext[F77_MAX_RANK]; int st[F77_MAX_RANK]; int lo[F77_MAX_RANK];
        int aa; int nt; int d; int saved; int sec;
        if (f77_sptr[t] && f77_sashape[t] && lx_t != T_LP) {
            /* another pointer: its descriptor */
            if (f77_srank[t] != f77_srank[ps]) { f77_error("a pointer's target is of its rank"); return; }
            f77_copy_n(f77_ptr_slot(ps), f77_ptr_slot(t), f77_iconst(4 + 12 * f77_srank[ps]));
            return;
        }
        if (f77_srank[t] == 0) { f77_error("an array pointer's target is an array"); return; }
        saved = f77_naa;
        sec = lx_t == T_LP;
        if (sec) {
            if (!f77_paren_has_colon()) { f77_error("an array pointer's target is an array or a section"); return; }
            f77_tok();
            f77_aa_section(t);
            aa = f77_act_aa;
        } else aa = f77_aa_new(t);
        if (aa < 0) { f77_naa = saved; return; }
        nt = 0;
        for (k = 0; k < f77_srank[t]; k++) if (!f77_aa_sec[aa] || f77_aa_trip[aa][k]) nt = nt + 1;
        if (nt != f77_srank[ps]) { f77_error("a pointer's target is of its rank"); f77_naa = saved; return; }
        d = hi_emit(HI_ADDI, HL_ADDR_TY, f77_aa_desc(aa, nt), -1, 0, NULL);   /* an assumed-shape array's own, maybe */
        f77_naa = saved;
        base = hi_emit(HI_LOAD, TY_INT, d, -1, 0, NULL);
        nt = 0;
        for (k = 0; k < f77_srank[t]; k++) {
            int dl; int dh;
            if (f77_aa_sec[aa] && !f77_aa_trip[aa][k]) continue;
            ext[nt] = hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, d, -1, 4 + 8 * nt, NULL), -1, 0, NULL);
            st[nt] = hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, d, -1, 8 + 8 * nt, NULL), -1, 0, NULL);
            if (sec) lo[nt] = f77_iconst(1);
            else { f77_dim_bounds(t, k, &dl, &dh); lo[nt] = dl; }
            nt = nt + 1;
        }
        f77_ptr_desc_set(ps, base, ext, st, lo);
    }
}

/* --- FORALL (Fortran 95 7.5.4) ----------------------------------------
 *
 *     FORALL (I = 1:N, J = 1:M, A(I, J) /= 0) B(I, J) = 1 / A(I, J)
 *     [name:] FORALL (header) ... END FORALL [name]
 *
 * Not a loop: the header's bounds are evaluated, then the mask for every
 * combination of the indexes, and then each statement of the body is
 * carried out in full for the combinations the mask kept -- every value
 * before any is stored -- before the next begins.
 *
 * An index is the header's own, of the type a variable of its name has
 * here and no more: a shadow INTEGER takes the name for the FORALL (the
 * variable's, hidden, comes back with its value untouched).
 *
 * The combinations are a level's.  The outermost FORALL without a mask
 * runs its indexes as loops, the first innermost, around each body
 * statement.  A mask, or a FORALL inside a FORALL -- whose bounds and
 * mask are evaluated for each combination of the outer one's, when the
 * inner statement is reached -- has them listed first: the values of all
 * the indexes in force, kept in a run-time vector that each body
 * statement then walks.
 *
 * A body statement is compiled once, inside that iteration.  When what
 * it reads may be what it stores (f77_overlap_scan), it stores to a copy
 * of the whole variable its left side names, and the copy is stored back
 * when every combination is done. */
#define F77_FA_MAXIX 8
static int f77_fa_n[F77_MAX_CTL];                   /* this level's indexes */
static int f77_fa_w[F77_MAX_CTL];                   /* ... and with the levels' around it */
static int f77_fa_sym[F77_MAX_CTL][F77_FA_MAXIX];   /* the w shadows, the outer levels' first */
static int f77_fa_real[F77_MAX_CTL][F77_FA_MAXIX];  /* the variables this level's n names hide */
static int f77_fa_lo[F77_MAX_CTL][F77_FA_MAXIX];    /* slots: this level's bounds and strides */
static int f77_fa_hi[F77_MAX_CTL][F77_FA_MAXIX];
static int f77_fa_st[F77_MAX_CTL][F77_FA_MAXIX];
static int f77_fa_list[F77_MAX_CTL];                /* slot of the listed combinations, -1: loops */
static int f77_fa_cnt[F77_MAX_CTL];                 /* slot of how many */

static int f77_fa_top(void) {
    return ctl_n > f77_ctl_base && ctl_kind[ctl_n - 1] == F77_CTL_FORALL ? ctl_n - 1 : -1;
}

/* The header's index names, read from the text before anything is
 * compiled: how many (at most max), or -1 with the error said.  *mask:
 * whether a mask follows them.  A bound or a stride names no index of
 * its own header (7.5.4.1): J = 1:I would silently read the variable I
 * the index I hides. */
static int f77_fa_names(char nm[][F77_MAX_NAME], int max, int *mask) {
    static char *shape = "a FORALL's header is name = first : last [: stride], ... [, mask]";
    int eq[F77_FA_MAXIX]; int pe[F77_FA_MAXIX];
    int end; int b; int e; int k; int j; int n; int depth; int i;
    end = f77_match_paren(6) - 1;
    n = 0;
    *mask = 0;
    b = 7;
    while (b <= end) {
        depth = 0;
        e = b;
        while (e < end) {
            if (lx_stmt[e] == '\'') {
                e = e + 1;
                while (e < end && lx_stmt[e] != '\'') e = e + 1;
            } else if (lx_stmt[e] == '(') depth = depth + 1;
            else if (lx_stmt[e] == ')') depth = depth - 1;
            else if (lx_stmt[e] == ',' && depth == 0) break;
            e = e + 1;
        }
        if (e > end) e = end;
        if (e == b) { f77_error(shape); return -1; }
        if (*mask) { f77_error("a FORALL's mask is the last thing in its header"); return -1; }
        k = b;
        while (k < e && (lx_isalpha(lx_stmt[k]) || lx_isdigit(lx_stmt[k]))) k = k + 1;
        if (lx_isalpha(lx_stmt[b]) && k < e && f77_eq_is_assign(k)) {
            if (n >= max) { f77_error("a FORALL has at most 8 indexes, those of the FORALLs around it counted"); return -1; }
            if (k - b >= F77_MAX_NAME) { f77_error(shape); return -1; }
            memcpy(nm[n], lx_stmt + b, (size_t)(k - b));
            nm[n][k - b] = 0;
            for (j = 0; j < n; j++)
                if (strcmp(nm[j], nm[n]) == 0) { f77_error("a FORALL's header names an index once"); return -1; }
            eq[n] = k;
            pe[n] = e;
            n = n + 1;
        } else {
            if (n == 0) { f77_error(shape); return -1; }
            *mask = 1;
        }
        b = e + 1;
    }
    if (n == 0) { f77_error(shape); return -1; }
    for (j = 0; j < n; j++) {
        i = eq[j] + 1;
        while (i < pe[j]) {
            if (lx_stmt[i] == '\'') {
                i = i + 1;
                while (i < pe[j] && lx_stmt[i] != '\'') i = i + 1;
                i = i + 1;
                continue;
            }
            if (lx_isalpha(lx_stmt[i]) && f77_name_starts(i, eq[j] + 1)) {
                b = i;
                while (i < pe[j] && (lx_isalpha(lx_stmt[i]) || lx_isdigit(lx_stmt[i]))) i = i + 1;
                for (k = 0; k < n; k++)
                    if ((int)strlen(nm[k]) == i - b && strncmp(nm[k], lx_stmt + b, (size_t)(i - b)) == 0) {
                        f77_error("a FORALL's bounds and strides name no index of its own header");
                        return -1;
                    }
                continue;
            }
            i = i + 1;
        }
    }
    return n;
}

/* Does a statement function of the unit name nm, other than as its
 * dummy?  Its text is the unit's, where an index's name is the variable
 * (14.1.3); expanded in the FORALL it would read the index. */
static int f77_fa_stf_names(char *nm) {
    int f; int i; int b; int e; int a; int n;
    n = (int)strlen(nm);
    for (f = 0; f < f77_stf_n; f++) {
        for (a = 0; a < f77_stf_nargs[f]; a++)
            if (strcmp(f77_stf_arg[f][a], nm) == 0) break;
        if (a < f77_stf_nargs[f]) continue;
        i = f77_stf_text[f];
        e = i + f77_stf_len[f];
        while (i < e) {
            if (f77_stf_pool[i] == '\'') {
                i = i + 1;
                while (i < e && f77_stf_pool[i] != '\'') i = i + 1;
                i = i + 1;
                continue;
            }
            if (!lx_isalpha(f77_stf_pool[i]) && !lx_isdigit(f77_stf_pool[i])) { i = i + 1; continue; }
            b = i;
            while (i < e && (lx_isalpha(f77_stf_pool[i]) || lx_isdigit(f77_stf_pool[i]))) i = i + 1;
            if (i - b == n && strncmp(f77_stf_pool + b, nm, (size_t)n) == 0) return 1;
        }
    }
    return 0;
}

/* A bound or a stride, the scanner at it, into its slot. */
static void f77_fa_bound(int slot) {
    int v;
    v = f77_expr();
    if (ex_ty != TY_INT || ex_log) { f77_error("a FORALL's bounds and strides are scalar INTEGER expressions"); return; }
    hi_emit(HI_STORE, TY_INT, slot, v, 0, NULL);
}

/* Level k's own indexes as loops over their bounds, the first innermost. */
static void f77_fa_loops_begin(int k, F77Loop *lp) {
    int j; int w0; int lo; int hi; int st;
    w0 = f77_fa_w[k] - f77_fa_n[k];
    for (j = f77_fa_n[k] - 1; j >= 0; j--) {
        lo = hi_emit(HI_LOAD, TY_INT, f77_fa_lo[k][j], -1, 0, NULL);
        hi = hi_emit(HI_LOAD, TY_INT, f77_fa_hi[k][j], -1, 0, NULL);
        st = hi_emit(HI_LOAD, TY_INT, f77_fa_st[k][j], -1, 0, NULL);
        f77_loop_begin(&lp[j], lo, hi, st);
        f77_store_sym_val(f77_fa_sym[k][w0 + j], hi_emit(HI_LOAD, TY_INT, lp[j].idx, -1, 0, NULL), TY_INT, -1);
    }
}
static void f77_fa_loops_end(int k, F77Loop *lp) {
    int j;
    for (j = 0; j < f77_fa_n[k]; j++) f77_loop_end(&lp[j]);
}

/* Level k's combinations, each in turn with every index in force set:
 * its loops, or a walk of its list. */
static void f77_fa_iter_begin(int k, F77Loop *lp) {
    int j; int at; int cnt; int v;
    if (f77_fa_list[k] < 0) { f77_fa_loops_begin(k, lp); return; }
    cnt = hi_emit(HI_LOAD, TY_INT, f77_fa_cnt[k], -1, 0, NULL);
    cnt = hi_emit(HI_ADDI, TY_INT, cnt, -1, -1, NULL);
    f77_loop_begin(&lp[0], f77_iconst(0), cnt, f77_iconst(1));
    at = hi_emit(HI_LOAD, TY_INT, lp[0].idx, -1, 0, NULL);
    at = hi_emit(HI_MUL, TY_INT, at, f77_iconst(4 * f77_fa_w[k]), 0, NULL);
    at = hi_emit(HI_ADD, HL_ADDR_TY, hi_emit(HI_LOAD, HL_ADDR_TY, f77_fa_list[k], -1, 0, NULL), at, 0, NULL);
    for (j = 0; j < f77_fa_w[k]; j++) {
        v = hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, at, -1, 4 * j, NULL), -1, 0, NULL);
        f77_store_sym_val(f77_fa_sym[k][j], v, TY_INT, -1);
    }
}
static void f77_fa_iter_end(int k, F77Loop *lp) {
    if (f77_fa_list[k] < 0) f77_fa_loops_end(k, lp);
    else f77_loop_end(&lp[0]);
}

/* The combination in force joins level k's list (the vector whose
 * handle is in hslot), through the buffer buf. */
static void f77_fa_push(int k, int hslot, int buf) {
    int j; int v; int args[3];
    for (j = 0; j < f77_fa_w[k]; j++) {
        v = f77_load_sym(f77_fa_sym[k][j]);
        hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, buf, -1, 4 * j, NULL), v, 0, NULL);
    }
    args[0] = hi_emit(HI_LOAD, HL_ADDR_TY, hslot, -1, 0, NULL);
    args[1] = buf;
    args[2] = f77_iconst(4 * f77_fa_w[k]);
    f77_call_i("f77_vec_pushn", 3, args);
}

/* Level k is over: its list freed, its names the variables' again. */
static void f77_fa_end(int k) {
    int j; int w0;
    if (f77_fa_list[k] >= 0) f77_tmp_free(hi_emit(HI_LOAD, HL_ADDR_TY, f77_fa_list[k], -1, 0, NULL));
    w0 = f77_fa_w[k] - f77_fa_n[k];
    for (j = 0; j < f77_fa_n[k]; j++) {
        strcpy(f77_sname[f77_fa_real[k][j]], f77_sname[f77_fa_sym[k][w0 + j]]);
        strcpy(f77_sname[f77_fa_sym[k][w0 + j]], "%T");
    }
}

/* The components a designator names after its base sy, whose name ends
 * at text offset i: how many before the last are POINTER or ALLOCATABLE,
 * and in *last whether the last is (0 too when it names none). */
static int f77_fa_path(int sy, int i, int *last) {
    int dt; int c; int np;
    np = 0;
    *last = 0;
    dt = f77_sty[sy] == TY_DERIVED ? f77_sdt[sy] : -1;
    if (i < lx_stmt_len && lx_stmt[i] == '(') i = f77_match_paren(i);
    while (i < lx_stmt_len && lx_stmt[i] == '%' && dt >= 0) {
        i = i + 1;
        c = f77_text_comp(dt, &i);
        if (c < 0) break;                   /* said where it is parsed */
        if (*last) np = np + 1;
        *last = f77_dc_ptr[c];
        if (i < lx_stmt_len && lx_stmt[i] == '(') i = f77_match_paren(i);
        dt = f77_dc_dt[c];
    }
    return np;
}

/* Does the scope define an operator?  One on a structure may be a
 * function then, whatever it is spelled. */
static int f77_op_any(void) {
    int i;
    for (i = f77_scope_base; i < f77_nsym; i++)
        if (strncmp(f77_sname[i], "OP:", 3) == 0) return 1;
    return 0;
}

/* May a FORALL's pointer assignment (the statement text; its pointer's
 * base s, whose name ends at e) read what it sets?  It sets pointers,
 * and reads subscripts and -- when its target is a pointer, or reached
 * through one -- pointers; a named target gives its address only, so
 * X(I)%NEXT => X(I + 1) reads no more than I. */
static int f77_fa_ptr_overlap(int s, int e, int via) {
    char rn[F77_MAX_NAME];
    int gt; int i; int n; int sy; int last; int depth; int m; int dtany;
    dtany = f77_op_any();
    gt = 0;
    depth = 0;
    while (gt + 1 < lx_stmt_len) {
        if (lx_stmt[gt] == '(') depth = depth + 1;
        else if (lx_stmt[gt] == ')') depth = depth - 1;
        else if (depth == 0 && lx_stmt[gt] == '=' && lx_stmt[gt + 1] == '>') break;
        gt = gt + 1;
    }
    i = gt + 2;
    if (i < lx_stmt_len && strcmp(lx_stmt + i, "NULL()") != 0) {
        n = 0;
        while (i < lx_stmt_len && (lx_isalpha(lx_stmt[i]) || lx_isdigit(lx_stmt[i]))) { if (n < F77_MAX_NAME - 1) rn[n++] = lx_stmt[i]; i = i + 1; }
        rn[n] = 0;
        sy = n > 0 && lx_isalpha(rn[0]) ? f77_sym_find(rn) : -1;
        if (sy < 0 || f77_sptr[sy] || f77_sexternal[sy] || f77_sme[sy] >= 0 || f77_find_func(rn) >= 0 ||
            f77_fa_path(sy, i, &last) > 0 || last)
            return f77_overlap_scan(e, lx_stmt_len, s, via, 0, dtany);
    }
    /* the subscripts: every group at depth 0 */
    i = e;
    while (i < lx_stmt_len) {
        if (lx_stmt[i] == '(') {
            m = f77_match_paren(i);
            if (f77_overlap_scan(i + 1, m - 1, s, via, 0, dtany)) return 1;
            i = m;
        } else i = i + 1;
    }
    return 0;
}

/* One statement of FORALL level k's body, in the statement text: an
 * assignment, or (ptr) a pointer assignment. */
static void f77_fa_body(int k, int ptr) {
    F77Loop lp[F77_FA_MAXIX];
    char nm[F77_MAX_NAME];
    int e; int n; int s; int j; int nerr0; int over; int np; int last; int own; int via;
    int clone; int at; int esz;
    int lo[F77_MAX_RANK]; int ext[F77_MAX_RANK]; int trip[F77_MAX_RANK]; int one[F77_MAX_RANK];
    int src;

    nerr0 = f77_nerr;
    e = 0;
    n = 0;
    while (e < lx_stmt_len && (lx_isalpha(lx_stmt[e]) || lx_isdigit(lx_stmt[e]))) { if (n < F77_MAX_NAME - 1) nm[n++] = lx_stmt[e]; e = e + 1; }
    nm[n] = 0;
    if (n == 0 || !lx_isalpha(nm[0])) {         /* no variable: the statement says so */
        if (ptr) f77_stmt_ptrassign(); else f77_stmt_assign();
        return;
    }
    s = f77_sym(nm);
    if (f77_nerr != nerr0) return;
    for (j = 0; j < f77_fa_w[k]; j++)
        if (f77_fa_sym[k][j] == s) { f77_error("a FORALL's index is not assigned in it"); return; }

    np = f77_fa_path(s, e, &last);
    via = f77_sptr[s] || f77_starg[s] || np > 0;
    over = 0;
    if (ptr) {
        if (f77_fa_ptr_overlap(s, e, via)) { f77_error("a FORALL pointer assignment that reads what it assigns is not supported"); return; }
    } else if (!f77_sparam[s] && !f77_sparr[s] &&
               (f77_srank[s] > 0 || f77_sty[s] == TY_DERIVED ||
                (f77_sty[s] == TY_CHAR && e < lx_stmt_len && lx_stmt[e] == '('))) {
        /* an implied DO's variable in an array constructor may be an
         * index's name, and A(I) there another element */
        own = strstr(lx_stmt, "(/") ? 0 : f77_toplevel('=', 0);
        over = f77_overlap_scan(e, lx_stmt_len, s, via || last, own > 0 ? own : 0, f77_op_any());
    }
    if (!over) {
        f77_fa_iter_begin(k, lp);
        if (ptr) f77_stmt_ptrassign(); else f77_stmt_assign();
        if (f77_dtp_n) f77_dtf_flush();
        f77_fa_iter_end(k, lp);
        return;
    }

    /* what is read may be what is stored: store to a copy of s */
    if (np > 0 || last) {
        f77_error("a FORALL assignment through a POINTER or ALLOCATABLE component that reads what it assigns is not supported");
        return;
    }
    if (f77_sty[s] == TY_DERIVED && f77_dt_nalloc(f77_sdt[s]) != 0) {
        f77_error("a FORALL assignment of structures with ALLOCATABLE components that reads what it assigns is not supported");
        return;
    }
    if (f77_srank[s] > 0 && f77_sassz[s]) {
        f77_error("a FORALL assignment to an assumed-size array that reads what it assigns is not supported");
        return;
    }
    esz = f77_esize_v(s);
    src = -1;
    if (f77_srank[s] > 0) {
        /* the whole array, at its own bounds: a pointer's descriptor
         * over heap bytes */
        int r; int d; int hi; int nel; int desc;
        r = f77_srank[s];
        desc = f77_char_temp(4 + 12 * r);
        nel = f77_iconst(1);
        for (d = 0; d < r; d++) {
            f77_dim_bounds(s, d, &lo[d], &hi);
            ext[d] = f77_extent(lo[d], hi, f77_iconst(1));
            trip[d] = 1;
            one[d] = f77_iconst(1);
            hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, desc, -1, 4 + 8 * d, NULL), ext[d], 0, NULL);
            hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, desc, -1, 8 + 8 * d, NULL), nel, 0, NULL);
            hi_emit(HI_STORE, TY_INT, hi_emit(HI_ADDI, HL_ADDR_TY, desc, -1, 4 + 8 * r + 4 * d, NULL), lo[d], 0, NULL);
            nel = hi_emit(HI_MUL, TY_INT, nel, ext[d], 0, NULL);
        }
        at = f77_tmp_bytes(hi_emit(HI_MUL, TY_INT, nel, esz, 0, NULL));
        hi_emit(HI_STORE, HL_ADDR_TY, desc, at, 0, NULL);
        clone = f77_hidden_array(f77_sty[s], f77_slog[s], f77_snar[s], r, desc);
        f77_sptr[clone] = 1;
        f77_char_like(clone, s);
        f77_sdt[clone] = f77_sdt[s];
        f77_section_copy(s, at, lo, trip, lo, one, ext, 0, esz, -1);
    } else {
        src = f77_sptr[s] ? f77_sval[f77_ptr_deref(s)] : f77_sval[s];
        at = f77_tmp_bytes(esz);
        f77_copy_n(at, src, esz);
        clone = f77_alias_at(s, at);
        f77_hid_name(nm);               /* not in place: the search would find it */
        strcpy(f77_sname[clone], nm);
    }
    f77_text_replace(0, e, clone);
    if (f77_nerr == nerr0) {
        f77_fa_iter_begin(k, lp);
        f77_stmt_assign();
        if (f77_dtp_n) f77_dtf_flush();
        f77_fa_iter_end(k, lp);
    }
    if (f77_srank[s] > 0) {
        f77_vec_n = 0;                  /* the statement's, done with */
        f77_section_copy(s, at, lo, trip, lo, one, ext, 1, esz, -1);
    } else {
        f77_copy_n(src, at, esz);
        strcpy(f77_sname[clone], "%D");
    }
    f77_tmp_free(at);
    f77_sstored[s] = 1;
}

/* FORALL (header), statement or construct. */
static void f77_stmt_forall(void) {
    char nm[F77_FA_MAXIX][F77_MAX_NAME];
    F77Loop lpu[F77_FA_MAXIX]; F77Loop lp[F77_FA_MAXIX];
    int up; int k; int w0; int n; int w; int j; int u; int mask; int nerr0; int s; int mk; int c;
    int hslot; int buf; int tail; int cls; int mty; int mlog; int args[1];
    static char *shape = "a FORALL's header is name = first : last [: stride], ... [, mask]";

    up = f77_fa_top();
    k = ctl_n;
    lx_t = T_EOF;
    if (k >= F77_MAX_CTL) { f77_error("control nesting too deep"); return; }
    w0 = up >= 0 ? f77_fa_w[up] : 0;
    nerr0 = f77_nerr;
    n = f77_fa_names(nm, F77_FA_MAXIX - w0, &mask);
    if (n < 0) return;
    w = w0 + n;
    for (j = 0; j < n; j++) {
        for (u = 0; u < w0; u++)
            if (strcmp(f77_sname[f77_fa_sym[up][u]], nm[j]) == 0) { f77_error("a FORALL's index names an index of the FORALL it is in"); return; }
        s = f77_sym(nm[j]);
        if (f77_nerr != nerr0) return;
        if (f77_sty[s] != TY_INT || f77_slog[s] || !f77_scalar_var(s)) {
            f77_error("a FORALL index is a scalar INTEGER variable");
            return;
        }
        if (f77_fa_stf_names(nm[j])) { f77_error("a FORALL index that a statement function of the unit names is not supported"); return; }
        f77_fa_real[k][j] = s;
    }
    if (f77_nsym + n > F77_MAX_SYM) { f77_error("too many symbols"); return; }

    /* everything the level keeps, made before a loop opens */
    f77_fa_n[k] = n;
    f77_fa_w[k] = w;
    f77_fa_list[k] = -1;
    for (j = 0; j < w0; j++) f77_fa_sym[k][j] = f77_fa_sym[up][j];
    for (j = 0; j < n; j++) {
        s = f77_sym_temp(TY_INT);
        f77_sstored[s] = 1;
        f77_fa_sym[k][w0 + j] = s;
        f77_fa_lo[k][j] = f77_int_temp();
        f77_fa_hi[k][j] = f77_int_temp();
        f77_fa_st[k][j] = f77_int_temp();
    }
    hslot = -1;
    buf = -1;
    if (up >= 0 || mask) {
        f77_fa_cnt[k] = f77_int_temp();
        hslot = f77_int_temp();
        buf = f77_char_temp(4 * w);
        hi_emit(HI_STORE, HL_ADDR_TY, hslot, f77_call_i("f77_vec_new", 0, args), 0, NULL);
    }

    /* the bounds, for each combination of the indexes around */
    if (up >= 0) f77_fa_iter_begin(up, lpu);
    mk = f77_tfree_mark();
    f77_scan_from(7);
    for (j = 0; j < n && f77_nerr == nerr0; j++) {
        if (lx_t != T_NAME) { f77_error(shape); break; }
        f77_tok();
        if (lx_t != T_ASSIGN) { f77_error(shape); break; }
        f77_tok();
        f77_fa_bound(f77_fa_lo[k][j]);
        if (f77_nerr != nerr0) break;
        if (lx_t != T_COLON) { f77_error(shape); break; }
        f77_tok();
        f77_fa_bound(f77_fa_hi[k][j]);
        if (f77_nerr != nerr0) break;
        if (lx_t == T_COLON) {
            f77_tok();
            f77_fa_bound(f77_fa_st[k][j]);
            if (f77_nerr != nerr0) break;
        } else hi_emit(HI_STORE, TY_INT, f77_fa_st[k][j], f77_iconst(1), 0, NULL);
        if (j < n - 1) {
            if (lx_t != T_COMMA) { f77_error(shape); break; }
            f77_tok();
        }
    }
    f77_tfree_to(mk);
    if (f77_nerr == nerr0 && lx_t != (mask ? T_COMMA : T_RP)) f77_error(shape);

    /* the names are the indexes' from here: the mask's, and the body's */
    for (j = 0; j < n; j++) {
        strcpy(f77_sname[f77_fa_sym[k][w0 + j]], nm[j]);
        f77_sname[f77_fa_real[k][j]][0] = '%';
    }
    if (hslot >= 0) {
        f77_fa_loops_begin(k, lp);
        if (mask && f77_nerr == nerr0) {
            int b_push; int b_skip;
            f77_tok();
            mk = f77_tfree_mark();
            c = f77_expr();
            mty = ex_ty;
            mlog = ex_log;
            f77_tfree_to(mk);
            if (f77_nerr == nerr0 && !(mty == TY_INT && mlog)) f77_error("a FORALL's mask is a scalar LOGICAL expression");
            if (f77_nerr == nerr0 && lx_t != T_RP) f77_error(shape);
            if (f77_nerr == nerr0) {
                b_push = hir_new_block();
                b_skip = hir_new_block();
                hi_emit(HI_BRC, TY_VOID, c, b_push, b_skip, NULL);
                f77_cur_blk_live = 0;
                f77_begin_blk(b_push);
                f77_fa_push(k, hslot, buf);
                f77_goto_blk(b_skip);
                f77_begin_blk(b_skip);
            }
        } else f77_fa_push(k, hslot, buf);
        f77_fa_loops_end(k, lp);
    }
    if (up >= 0) f77_fa_iter_end(up, lpu);
    if (hslot >= 0) {
        args[0] = hi_emit(HI_LOAD, HL_ADDR_TY, hslot, -1, 0, NULL);
        hi_emit(HI_STORE, TY_INT, f77_fa_cnt[k], f77_call_i("f77_vec_count", 1, args), 0, NULL);
        f77_fa_list[k] = f77_int_temp();
        hi_emit(HI_STORE, HL_ADDR_TY, f77_fa_list[k], f77_call_i("f77_vec_take", 1, args), 0, NULL);
    }
    lx_t = T_EOF;
    if (f77_nerr != nerr0) { f77_fa_list[k] = -1; f77_fa_end(k); return; }

    ctl_kind[k] = F77_CTL_FORALL;
    ctl_else[k] = 0;
    ctl_name[k][0] = 0;
    ctl_n = k + 1;
    tail = f77_match_paren(6);          /* a hoist may have moved it */
    if (tail == lx_stmt_len) return;    /* the construct: END FORALL ends it */

    /* the FORALL statement: its one assignment is the body */
    lx_stmt_keep_from(tail);
    f77_vec_n = 0;
    cls = f77_classify();
    if (cls == S_ASSIGN) f77_fa_body(k, 0);
    else if (cls == S_KEYWORD && f77_is_ptrassign()) f77_fa_body(k, 1);
    else f77_error("a FORALL statement's statement is an assignment or a pointer assignment");
    ctl_n = k;
    f77_fa_end(k);
}

/* Dispatch one statement.  Called once per assembled statement. */
/* DATA among the executable statements (F77 3.5, F90 2.3.1): its
 * variables are static and their values the program's from the start,
 * wherever it stands, but the storage of a unit is laid out where its
 * declarations end.  So there, before the layout, the rest of the
 * unit's body is read ahead and each DATA in it taken as though it
 * stood with the declarations; reached again in its place, it is
 * passed over.  A unit with DATA is never spliced (f77_unosplice), so
 * this is the unit's own compilation. */
static void f77_data_ahead(void) {
    F77LxSave sv;
    int pos; int line; int sline; int label; int after; int tail;
    char cname[64];
    f77_ldata_n = 0;
    if (f77_is_unit_end() || f77_is_contains()) return;    /* nothing of the unit's is ahead */
    f77_lx_save(&sv);
    pos = lx_pos; line = lx_line; sline = lx_stmt_line; label = lx_stmt_label;
    after = lx_after_blank; tail = f77_if_tail;
    strcpy(cname, lx_stmt_cname);
    while (f77_next_stmt()) {
        if (f77_is_unit_end() || f77_is_contains()) break;
        if (f77_unit_header_ty() >= 0 || f77_starts("SUBROUTINE") || f77_starts("PROGRAM") ||
            f77_starts("BLOCKDATA") || (f77_starts("MODULE") && !f77_starts("MODULEPROCEDURE"))) break;
        if (f77_classify() != S_KEYWORD || !f77_starts("DATA")) continue;
        if (f77_ldata_n >= F77_MAX_LATE_DATA) { f77_error("too many DATA statements after the first executable statement"); break; }
        f77_ldata_line[f77_ldata_n++] = lx_stmt_line;
        lx_t = T_EOF;
        f77_stmt_data(f77_starts("DATA"));
    }
    lx_pos = pos; lx_line = line; lx_stmt_line = sline; lx_stmt_label = label;
    lx_after_blank = after; f77_if_tail = tail;
    strcpy(lx_stmt_cname, cname);
    f77_lx_restore(&sv);
}

static void f77_statement(void) {
    int cls;
    int n;
    int c;
    int b_then;
    int b_else;
    int b_end;
    int lab;
    int nerr0;
    int ctl_n0;
    const char *dterm;
    char cname[64];

    /* A statement no handler scans leaves no tokens; one that
     * is scanned must be used up (see done:) */
    lx_t = T_EOF;
    nerr0 = f77_nerr;
    f77_vec_n = 0;                     /* a statement's vector subscripts (f77_sec_at) */
    cls = f77_classify();
    /* a labelled DO's end, judged before a logical IF's statement is
     * classified in its turn */
    dterm = lx_stmt_label >= 0 ? f77_do_term_bad(cls) : 0;
    if (f77_decls_open && !f77_ib_in && !f77_td_in && f77_inline_depth == 0 && f77_stmt_is_declaration(cls) &&
        !f77_starts("IMPLICIT") && !f77_starts("PARAMETER") && !f77_starts("FORMAT") && !f77_starts("ENTRY") &&
        !f77_starts("USE") && !f77_starts("PROGRAM") && !f77_starts("SUBROUTINE") && !f77_starts("MODULE") &&
        !f77_starts("BLOCKDATA") && f77_unit_header_ty() < 0)
        f77_imp_late = 1;      /* F77 3.5, F90 2.3.1: IMPLICIT before them */

    /* A construct name (the card reader took it off the text) is on a
     * DO or a block IF; the construct pushed is given it at done: */
    strcpy(cname, lx_stmt_cname);
    lx_stmt_cname[0] = 0;
    ctl_n0 = ctl_n;
    if (cname[0]) {
        if (cls == S_IF_LOGIC) { f77_error("a construct name is on a block IF, not a logical IF"); goto done; }
        if (!(cls == S_DO || cls == S_IF_BLOCK || f77_is_dowhile() || f77_is_doforever() ||
              (cls == S_KEYWORD && f77_starts("SELECTCASE(")) ||
              (cls == S_KEYWORD && f77_starts("WHERE(") && f77_match_paren(5) == lx_stmt_len) ||
              (cls == S_KEYWORD && f77_forall_tail() == lx_stmt_len))) {
            f77_error("a construct name is on DO, IF (...) THEN, SELECT CASE, WHERE (...) or FORALL (...) only");
            goto done;
        }
        f77_cname_define(cname);
    }

    /* A WHERE construct's body, and a FORALL's (Fortran 95 7.5.3, 7.5.4):
     * nothing else -- asked before anything is dispatched, a SELECT CASE,
     * a declaration and a FORMAT included.  The unit's END goes on, to
     * be told what it leaves open. */
    if (ctl_n > f77_ctl_base && ctl_kind[ctl_n - 1] == F77_CTL_WHERE && cls != S_ASSIGN &&
        !f77_starts("ELSEWHERE") && !f77_starts("ENDWHERE") && !f77_starts("WHERE(") &&
        !f77_is_unit_end() && !f77_is_contains()) {
        f77_error("a WHERE construct holds array assignments only");
        goto done;
    }
    if (f77_fa_top() >= 0 && cls != S_ASSIGN &&
        !(cls == S_KEYWORD && (f77_forall_tail() || f77_is_ptrassign() ||
                               (f77_starts("ENDFORALL") && f77_name_tail(9)))) &&
        !f77_is_unit_end() && !f77_is_contains()) {
        f77_error(f77_starts("WHERE(") ? "a WHERE in a FORALL is not supported"
                                       : "a FORALL construct holds assignments, pointer assignments and FORALLs only");
        goto done;
    }

    /* Fortran 90: the statements of an INTERFACE block, and USE */
    if (f77_iface_stmt()) goto done;
    /* Fortran 90's derived types: a definition's statements */
    if (f77_td_in && f77_td_stmt(cls)) goto done;
    if (cls == S_KEYWORD && f77_is_typedef()) { f77_td_begin(); goto done; }
    if (cls == S_KEYWORD && (n = f77_starts("USE")) != 0) {
        f77_stmt_use(n);
        goto done;
    }
    if (cls == S_KEYWORD && f77_starts("INTERFACE")) {
        f77_stmt_interface();
        goto done;
    }
    if (cls == S_KEYWORD && f77_starts("MODULE") && f77_ukind[f77_cur_unit] == F77_UNIT_MODULE &&
        !f77_starts("MODULEPROCEDURE")) goto done;               /* the module's own header */

    if (cls == S_ASSIGN && f77_stf_define()) goto done;

    /* Declarations must all precede executable statements, so the first
     * executable one is where every dummy's type is finally known --
     * and therefore where the static layout and the scalar copies are
     * emitted.  That happens BEFORE the label's block is opened: the
     * layout emits hidden-argument PARAMs and must stay in the entry
     * block, and it runs once, which a labelled first statement (a
     * loop target) would not guarantee. */
    if (f77_decls_open && !f77_stmt_is_declaration(cls)) { f77_data_ahead(); f77_emit_copyin(); }
    if (f77_entry_state == 1 && !f77_decls_open) {
        /* The text before the ENTRY: reached only by a GO TO */
        f77_goto_blk(f77_entry_blk);
        f77_entry_state = 2;
    }

    /* A labelled statement starts (or continues into) that label's
     * block, so GOTOs and DO terminals both land correctly. */
    if (lx_stmt_label >= 0) {
        int b;
        b = f77_label_blk(lx_stmt_label);
        { int q; for (q = f77_label_base; q < f77_nlabel; q++)
            if (f77_lnum[q] == lx_stmt_label) {
                /* one statement of the unit (3.4): on two, a GO TO went
                 * to both, the second running after the first */
                if (f77_ldef[q] == 1 && !f77_nerr) {
                    char m[64];
                    sprintf(m, "statement label %d is on two statements", lx_stmt_label);
                    f77_error(m);
                }
                if (f77_ldef[q] == 0 && !f77_starts("FORMAT")) {
                    /* a label named before the innermost open DO began
                     * was named from outside its range (11.10.8): a GO
                     * TO to it starts the loop's body with no trip
                     * count.  Out and back in again names it inside. */
                    int k;
                    k = ctl_n - 1;
                    while (k >= f77_ctl_base && ctl_kind[k] != F77_CTL_DO) k = k - 1;
                    if (k >= f77_ctl_base && q < ctl_lab0[k] && ctl_label[k] != lx_stmt_label && !f77_nerr)
                        f77_error("a jump from before a DO loop into its range");
                }
                f77_ldef[q] = 1;
            } }
        f77_goto_blk(b);
        f77_begin_blk(b);
    }

    /* An unlabelled statement after RETURN, GOTO or STOP is unreachable,
     * but it is still compiled -- and it must not land in the block the
     * terminator just closed.  The backend's contract is that a
     * terminator is the LAST instruction of its block (the codegen drops
     * the jump of a RET or BR to the block laid out next, so anything
     * after it would run): the body of the next ENTRY, parsed here as
     * dead code, called through a phantom dummy's address in FCVS FM509
     * once the re-synced backend took that liberty.  So: a fresh block,
     * which has no predecessor and is removed as dead. */
    if (!f77_cur_blk_live && !f77_stmt_is_declaration(cls))
        f77_begin_blk(hir_new_block());

    /* SELECT CASE (Fortran 90) */
    if (cls == S_KEYWORD && f77_starts("SELECTCASE(")) { f77_stmt_select(); goto done; }
    if (cls == S_KEYWORD && (f77_starts("CASE(") || f77_starts("CASEDEFAULT"))) { f77_stmt_case(); goto done; }
    if (cls == S_KEYWORD && f77_starts("ENDSELECT") && f77_name_tail(9)) { f77_stmt_endselect(); goto done; }
    if (ctl_n > f77_ctl_base && ctl_kind[ctl_n - 1] == F77_CTL_SELECT && !ctl_sbody[ctl_n - 1]) {
        f77_error("only a CASE statement may follow SELECT CASE");
        goto done;
    }
    /* FORALL (Fortran 95) */
    c = f77_fa_top();
    if (c >= 0 && cls == S_ASSIGN) { f77_fa_body(c, 0); goto done; }
    if (cls == S_KEYWORD && f77_forall_tail()) { f77_stmt_forall(); goto done; }
    if (c >= 0 && cls == S_KEYWORD && f77_is_ptrassign()) { f77_fa_body(c, 1); goto done; }
    if (cls == S_KEYWORD && f77_starts("ENDFORALL") && f77_name_tail(9)) {
        if (c < 0) { f77_error("END FORALL without FORALL"); goto done; }
        f77_cname_match(c, f77_name_tail(9), "END FORALL");
        ctl_n = c;
        f77_fa_end(c);
        goto done;
    }
    if (cls == S_ASSIGN)   { f77_stmt_assign(); goto done; }
    if (cls == S_KEYWORD && f77_is_ptrassign()) { f77_stmt_ptrassign(); goto done; }
    if (cls == S_KEYWORD && (n = f77_starts("NULLIFY")) != 0 && lx_stmt[n] == '(') {
        /* NULLIFY (pointers): disassociated */
        f77_scan_from(n);
        f77_tok();
        for (;;) {
            int ps;
            ps = f77_ptr_object();
            if (ps < 0) break;
            hi_emit(HI_STORE, TY_INT, f77_ptr_slot(ps), f77_iconst(0), 0, NULL);
            if (lx_t != T_COMMA) break;
            f77_tok();
        }
        if (lx_t != T_RP) { f77_error("expected ) after NULLIFY's pointers"); goto done; }
        f77_tok();
        goto done;
    }
    if (cls == S_DO)       { f77_open_do();     goto done; }

    if (cls == S_IF_LOGIC &&
        f77_if_tail < lx_stmt_len &&
        lx_stmt[f77_if_tail] >= '0' && lx_stmt[f77_if_tail] <= '9') {
        /* Arithmetic IF: IF (e) l1, l2, l3 -- branch on the sign of e.
         * No statement can begin with a digit, so a digit after the
         * closing paren can only be the first label.  Both compares
         * are emitted up front in the current block (which dominates
         * the middle one), then two conditional branches chain. */
        int v;
        int vty;
        int vhi;
        int c_neg;
        int c_eq;
        int l1, l2, l3;
        int b_mid;
        f77_scan_from(2);
        v = f77_expr();          /* parses the (e) as a parenthesised primary */
        vty = ex_ty;
        vhi = ex_hi;
        if (lx_t != T_ICON) { f77_error("arithmetic IF needs three labels"); goto done; }
        l1 = lex_ival; f77_tok();
        if (lx_t != T_COMMA) { f77_error("arithmetic IF needs three labels"); goto done; }
        f77_tok();
        if (lx_t != T_ICON) { f77_error("arithmetic IF needs three labels"); goto done; }
        l2 = lex_ival; f77_tok();
        if (lx_t != T_COMMA) { f77_error("arithmetic IF needs three labels"); goto done; }
        f77_tok();
        if (lx_t != T_ICON) { f77_error("arithmetic IF needs three labels"); goto done; }
        l3 = lex_ival; f77_tok();

        if (vty == TY_DOUBLE) {
            int z;
            int zhi;
            z = f77_dconst(0.0, &zhi);
            c_neg = f77_fp64_call2("__fp64_lt", v, vhi, z, zhi, NULL);
            c_eq = f77_fp64_call2("__fp64_eq", v, vhi, z, zhi, NULL);
        } else if (vty == TY_FLOAT) {
            int z;
            z = f77_rconst(0.0);
            c_neg = hi_emit(HI_FLT, TY_INT, v, z, 0, NULL);
            c_eq = hi_emit(HI_FEQ, TY_INT, v, z, 0, NULL);
        } else {
            c_neg = hi_emit(HI_SLT, TY_INT, v, f77_iconst(0), 0, NULL);
            c_eq = hi_emit(HI_SEQ, TY_INT, v, f77_iconst(0), 0, NULL);
        }
        b_mid = hir_new_block();
        hi_emit(HI_BRC, TY_VOID, c_neg, f77_label_blk(l1), b_mid, NULL);
        f77_cur_blk_live = 0;
        f77_begin_blk(b_mid);
        {
            /* one at a time: f77_label_blk makes a label's block on first
             * sight, and C leaves the order of a call's arguments open,
             * so as arguments the two blocks came out numbered one way
             * by gcc on x86_64 and the other by gcc on arm64 and clang */
            int b2;
            int b3;
            b2 = f77_label_blk(l2);
            b3 = f77_label_blk(l3);
            hi_emit(HI_BRC, TY_VOID, c_eq, b2, b3, NULL);
        }
        f77_cur_blk_live = 0;
        goto done;
    }

    if (cls == S_IF_LOGIC) {
        /* IF (e) stmt -- execute stmt only when e is true. */
        f77_scan_from(2);
        c = f77_expr();
        f77_cond_is_logical();
        f77_if_tail = f77_match_paren(2);     /* f77_hoist may have moved it */
        b_then = hir_new_block();
        b_end = hir_new_block();
        hi_emit(HI_BRC, TY_VOID, c, b_then, b_end, NULL);
        f77_cur_blk_live = 0;
        f77_begin_blk(b_then);
        {
            /* Re-classify the tail as a statement in its own right by
             * shifting it to the front of the buffer. */
            int tail;
            int save_label;
            int ctl_n1;
            tail = f77_if_tail;
            save_label = lx_stmt_label;
            lx_stmt_keep_from(tail);
            lx_stmt_label = -1;
            ctl_n1 = ctl_n;
            f77_statement();
            lx_stmt_label = save_label;
            /* IF (L) DO I = 1, 3 and IF (L) END IF had been taken, and a
             * construct opened or closed inside the IF's own blocks */
            if (ctl_n != ctl_n1 && f77_nerr == nerr0) f77_error("a logical IF's statement neither begins nor ends a construct");
        }
        f77_goto_blk(b_end);
        f77_begin_blk(b_end);
        goto done;
    }

    if (cls == S_IF_BLOCK) {
        f77_scan_from(2);
        c = f77_expr();
        f77_cond_is_logical();
        if (lx_t == T_NAME && strcmp(lex_name, "THEN") == 0) f77_tok();
        b_then = hir_new_block();
        b_else = hir_new_block();
        b_end = hir_new_block();
        hi_emit(HI_BRC, TY_VOID, c, b_then, b_else, NULL);
        f77_cur_blk_live = 0;
        f77_begin_blk(b_then);
        if (ctl_n >= F77_MAX_CTL) { f77_error("control nesting too deep"); goto done; }
        ctl_kind[ctl_n] = F77_CTL_IF;
        ctl_else[ctl_n] = b_else;
        ctl_exit[ctl_n] = b_end;
        ctl_lab0[ctl_n] = f77_nlabel;
        ctl_n = ctl_n + 1;
        goto done;
    }

    /* --- keyword statements --- */

    if (f77_starts("PROGRAM")) {
        /* the name is documentation, but the statement is PROGRAM name
         * (PROGRAM alone, PROGRAM 1.0, PROGRAM .EQ. all passed) */
        f77_scan_from(7);
        if (lx_t != T_NAME) { f77_error("PROGRAM needs a name"); goto done; }
        f77_tok();
        if (lx_t != T_EOF) f77_error("unexpected text after the PROGRAM statement's name");
        goto done;
    }

    if (f77_starts("FORMAT")) {                /* collected in phase 1 */
        /* fort370: checked here, once, where its line is known */
        if (f77_inline_depth == 0 && lx_stmt_len > 6 && lx_stmt[6] == '(')
            f77_check_format(lx_stmt + 6, lx_stmt_len - 6);
        goto done;
    }

    if ((n = f77_starts("WRITE")) != 0) { f77_stmt_write(n); goto done; }
    if ((n = f77_starts("PRINT")) != 0) { f77_stmt_print(n); goto done; }
    if ((n = f77_starts("READ")) != 0)  { f77_stmt_read(n);  goto done; }
    if ((n = f77_starts("OPEN")) != 0)  { f77_stmt_open(n);  goto done; }
    if ((n = f77_starts("CLOSE")) != 0) { f77_stmt_close(n); goto done; }
    if (f77_starts("EXIT")) { f77_stmt_exit_cycle(0); goto done; }
    if ((n = f77_starts("ALLOCATE")) != 0) { f77_stmt_allocate(n, 1); goto done; }
    if ((n = f77_starts("DEALLOCATE")) != 0) { f77_stmt_allocate(n, 0); goto done; }
    if (f77_starts("CYCLE")) { f77_stmt_exit_cycle(1); goto done; }
    if ((n = f77_starts("INQUIRE")) != 0) { f77_stmt_inquire(n); goto done; }
    if ((n = f77_starts("REWIND")) != 0) { f77_stmt_position(n, "REWIND", "f77_rewind"); goto done; }
    if ((n = f77_starts("BACKSPACE")) != 0) { f77_stmt_position(n, "BACKSPACE", "f77_backspace"); goto done; }
    if ((n = f77_starts("EQUIVALENCE")) != 0) { f77_stmt_equivalence(n); goto done; }
    if (f77_starts("CHARACTER")) { f77_stmt_decl(TY_CHAR, 9); goto done; }
    if (f77_starts("COMPLEX")) { f77_stmt_decl(TY_CPLX, 7); goto done; }
    if (f77_starts("BLOCKDATA")) goto done;    /* this unit's own header */
    if ((n = f77_starts("EXTERNAL")) != 0) {
        /* Names of external procedures.  Recorded so that passing one
         * as an actual argument is refused instead of passing the
         * address of a variable of that name. */
        if (!f77_decls_open && f77_inline_depth == 0) {
            f77_error("EXTERNAL after the first executable statement");
            goto done;
        }
        if (strncmp(lx_stmt + n, "::", 2) == 0) n = n + 2;    /* Fortran 90 */
        f77_scan_from(n);
        while (lx_t == T_NAME) {
            f77_sexternal[f77_sym(lex_name)] = 1;
            f77_tok();
            if (lx_t != T_COMMA) break;
            f77_tok();
        }
        goto done;
    }
    if ((n = f77_starts("INTRINSIC")) != 0) {
        if (!f77_decls_open && f77_inline_depth == 0) {
            f77_error("INTRINSIC after the first executable statement");
            goto done;
        }
        if (strncmp(lx_stmt + n, "::", 2) == 0) n = n + 2;    /* Fortran 90 */
        f77_scan_from(n);
        while (lx_t == T_NAME) {
            f77_sintrinsic[f77_sym(lex_name)] = 1;
            f77_tok();
            if (lx_t != T_COMMA) break;
            f77_tok();
        }
        goto done;
    }
    if ((n = f77_starts("NAMELIST")) != 0) { f77_stmt_namelist(n); goto done; }
    if ((n = f77_starts("ASSIGN")) != 0) { f77_stmt_assign_label(n); goto done; }
    if ((n = f77_starts("PAUSE")) != 0) {
        int args[2];
        f77_deleted("PAUSE");
        f77_scan_from(n);
        if (lx_t == T_SCON) {
            args[0] = hi_emit(HI_SADDR, HL_ADDR_TY, -1, -1, lex_sidx, NULL);
            args[1] = f77_iconst(lex_slen);
        } else if (lx_t == T_ICON) {
            int si;
            si = f77_intern_str(lx_stmt + n, lx_stmt_len - n);
            args[0] = hi_emit(HI_SADDR, HL_ADDR_TY, -1, -1, si, NULL);
            args[1] = f77_iconst(lx_stmt_len - n);
        } else {
            args[0] = f77_iconst(0);
            args[1] = f77_iconst(0);
        }
        if (lx_t == T_SCON || lx_t == T_ICON) f77_tok();
        f77_call_i("f77_pause", 2, args);
        goto done;
    }
    if (f77_starts("ENTRY")) {
        /* A no-op in the flow, except where the unit being compiled is
         * this ENTRY: its code begins here (falling into an ENTRY
         * statement goes on past it, as for any other). */
        if (f77_entry_state == 2 && lx_stmt_line == f77_entry_line) {
            f77_goto_blk(f77_entry_blk);
            f77_begin_blk(f77_entry_blk);
            f77_entry_state = 3;
        }
        goto done;
    }


    if (f77_starts("SUBROUTINE") || f77_unit_header_ty() >= 0) {
        /* The header was consumed by f77_bind_unit() before the body
         * was parsed; seeing it here means it is this unit's own
         * header, which needs no code. */
        goto done;
    }

    if ((n = f77_starts("RETURN")) != 0) {
        /* RETURN [e]: e selects an alternate return in the caller. */
        f77_scan_from(n);
        f77_ret_code = -1;
        if (lx_t != T_EOF) {
            f77_ret_code = f77_expr();
            f77_ret_code = f77_cvt(f77_ret_code, &ex_hi, ex_ty, TY_INT);
        }
        f77_emit_return();
        f77_ret_code = -1;
        goto done;
    }

    if ((n = f77_starts("CALL")) != 0) {
        f77_stmt_call(n);
        goto done;
    }

    if (f77_starts("CONTINUE")) goto done;
    if (f77_starts("INTEGER"))  { f77_stmt_decl(TY_INT,   7); goto done; }
    if (cls == S_KEYWORD && f77_starts("TYPE(")) { f77_stmt_decl(TY_DERIVED, 4); goto done; }
    if (f77_starts("LOGICAL"))  { f77_decl_log = 1; f77_stmt_decl(TY_INT, 7); f77_decl_log = 0; goto done; }
    if (f77_starts("DOUBLEPRECISION")) { f77_stmt_decl(TY_DOUBLE, 15); goto done; }
    if (f77_starts("DOUBLECOMPLEX")) { f77_stmt_decl(TY_DCPLX, 13); goto done; }
    if (f77_starts("DIMENSION")) { f77_stmt_decl(-1, 9); goto done; }
    if (f77_starts("REAL"))     { f77_stmt_decl(TY_FLOAT, 4); goto done; }
    if ((n = f77_starts("COMMON")) != 0) { f77_stmt_common(n); goto done; }
    if ((n = f77_starts("SAVE")) != 0)   {
        if (strncmp(lx_stmt + n, "::", 2) == 0) n = n + 2;    /* Fortran 90 */
        f77_stmt_save(n);
        goto done;
    }
    if ((n = f77_starts("PARAMETER")) != 0) { f77_stmt_parameter(n); goto done; }
    if (cls == S_KEYWORD && (n = f77_starts("PUBLIC")) != 0) { f77_stmt_access(0, n); goto done; }
    if (cls == S_KEYWORD && ((n = f77_starts("POINTER")) != 0 || (n = f77_starts("TARGET")) != 0)) {
        /* POINTER [::] names, TARGET [::] names -- with shapes */
        int ptr;
        ptr = lx_stmt[0] == 'P';
        if (strncmp(lx_stmt + n, "::", 2) == 0) n = n + 2;
        else if (lx_stmt[n] == '(') { f77_error("a Cray pointer is not Fortran 90"); goto done; }
        f77_scan_from(n);
        while (lx_t == T_NAME) {
            int ts;
            ts = f77_sym_decl(lex_name);
            f77_tok();
            if (lx_t == T_LP) { if (ptr) { if (!f77_parse_deferred(ts)) goto done; } else f77_parse_dims(ts); }
            if (ptr) { if (!f77_ptr_note(ts)) goto done; }
            else { f77_starg[ts] = 1; f77_realloc_sym(ts); }
            if (lx_t != T_COMMA) break;
            f77_tok();
        }
        goto done;
    }
    if (cls == S_KEYWORD && (n = f77_starts("ALLOCATABLE")) != 0) {
        /* ALLOCATABLE [::] name [(:...)], ... */
        if (strncmp(lx_stmt + n, "::", 2) == 0) n = n + 2;
        f77_scan_from(n);
        while (lx_t == T_NAME) {
            int ts;
            ts = f77_sym_decl(lex_name);
            f77_tok();
            if (f77_sarg[ts]) { f77_error("an ALLOCATABLE dummy argument is not supported"); goto done; }
            if (lx_t == T_LP) {
                if (f77_srank[ts] > 0) {
                    char m[F77_MAX_NAME + 40];
                    sprintf(m, "%s already has its dimensions", f77_sname[ts]);
                    f77_error(m);
                    goto done;
                }
                if (!f77_parse_deferred(ts)) goto done;
                f77_realloc_sym(ts);
            } else if (!f77_salloc[ts]) {
                f77_error("an ALLOCATABLE array needs its rank, as (:) or (:,:)");
                goto done;
            }
            if (lx_t != T_COMMA) break;
            f77_tok();
        }
        goto done;
    }
    if (cls == S_KEYWORD && (n = f77_starts("INTENT(")) != 0) {
        /* INTENT (IN | OUT | INOUT) [::] dummies */
        int out;
        f77_scan_from(n - 1);
        f77_tok();
        if (lx_t != T_NAME || (strcmp(lex_name, "IN") != 0 && strcmp(lex_name, "OUT") != 0 && strcmp(lex_name, "INOUT") != 0)) {
            f77_error("INTENT needs (IN), (OUT) or (INOUT)");
            goto done;
        }
        out = strcmp(lex_name, "OUT") == 0;
        f77_tok();
        if (lx_t != T_RP) { f77_error("expected ) after INTENT"); goto done; }
        f77_tok();
        if (lx_t == T_COLON) { f77_tok(); if (lx_t != T_COLON) { f77_error("expected :: in an INTENT statement"); goto done; } f77_tok(); }
        while (lx_t == T_NAME) {
            int ts;
            ts = f77_sym(lex_name);
            if (f77_inline_depth == 0 && (!f77_sarg[ts] || ts == f77_result_sym)) { f77_error("INTENT is a dummy argument's"); goto done; }
            if (out) f77_sintout[ts] = 1;
            f77_tok();
            if (lx_t != T_COMMA) break;
            f77_tok();
        }
        goto done;
    }
    if (cls == S_KEYWORD && (n = f77_starts("OPTIONAL")) != 0) {
        /* OPTIONAL [::] dummies */
        if (strncmp(lx_stmt + n, "::", 2) == 0) n = n + 2;
        f77_scan_from(n);
        while (lx_t == T_NAME) {
            f77_opt_note(f77_sym(lex_name));
            f77_tok();
            if (lx_t != T_COMMA) break;
            f77_tok();
        }
        goto done;
    }
    if (cls == S_KEYWORD && (n = f77_starts("PRIVATE")) != 0) { f77_stmt_access(1, n); goto done; }
    if ((n = f77_starts("DATA")) != 0)   { f77_stmt_data(n);   goto done; }
    if ((n = f77_starts("IMPLICIT")) != 0) { f77_stmt_implicit(n); goto done; }

    if (f77_starts("WHERE(") && cls == S_KEYWORD) { f77_stmt_where(); goto done; }
    if (cls == S_KEYWORD && f77_starts("ELSEWHERE") && ctl_n > f77_ctl_base && ctl_kind[ctl_n - 1] == F77_CTL_WHERE) {
        f77_stmt_elsewhere();
        goto done;
    }
    if (cls == S_KEYWORD && f77_starts("ENDWHERE") && f77_name_tail(8)) {
        if (!(ctl_n > f77_ctl_base && ctl_kind[ctl_n - 1] == F77_CTL_WHERE)) { f77_error("END WHERE without WHERE"); goto done; }
        f77_cname_match(ctl_n - 1, f77_name_tail(8), "END WHERE");
        ctl_n = ctl_n - 1;
        f77_where_end();
        goto done;
    }
    if (f77_starts("ELSEIF(")) {
        /* ELSE IF (e) THEN [name] -- close the current arm, open a new
         * test in the pending else block.  (ELSE IFX, the construct
         * named IFX, is the ELSE below.) */
        if (ctl_n == 0 || ctl_kind[ctl_n - 1] != F77_CTL_IF) {
            f77_error("ELSE IF without IF");
            goto done;
        }
        if (ctl_else[ctl_n - 1] < 0) { f77_error("ELSE IF after ELSE"); goto done; }
        {
            /* THEN and the name are one token once the blanks are
             * gone (THENOUTER): read from the text */
            int after;
            char *nm;
            after = f77_match_paren(6);
            nm = 0;
            if (after + 4 <= lx_stmt_len && strncmp(lx_stmt + after, "THEN", 4) == 0)
                nm = f77_name_tail(after + 4);
            if (!nm) { f77_error("ELSE IF (e) needs THEN, and nothing after it but a construct name"); goto done; }
            f77_cname_match_opt(ctl_n - 1, nm, "ELSE IF");
        }
        f77_goto_blk(ctl_exit[ctl_n - 1]);
        f77_begin_blk(ctl_else[ctl_n - 1]);
        f77_scan_from(7);
        c = f77_expr();
        f77_cond_is_logical();
        if (lx_t != T_RP) { f77_error("expected ) in ELSE IF"); goto done; }
        lx_t = T_EOF;                           /* THEN [name]: checked above */
        b_then = hir_new_block();
        b_else = hir_new_block();
        hi_emit(HI_BRC, TY_VOID, c, b_then, b_else, NULL);
        f77_cur_blk_live = 0;
        ctl_else[ctl_n - 1] = b_else;
        f77_begin_blk(b_then);
        goto done;
    }

    if (f77_starts("ELSE")) {
        char *nm;
        if (ctl_n == 0 || ctl_kind[ctl_n - 1] != F77_CTL_IF) {
            f77_error("ELSE without IF");
            goto done;
        }
        if ((nm = f77_name_tail(4)) == 0) { f77_error("unexpected text after ELSE"); goto done; }
        if (ctl_else[ctl_n - 1] < 0) { f77_error("a second ELSE in one IF construct"); goto done; }
        f77_cname_match_opt(ctl_n - 1, nm, "ELSE");
        f77_goto_blk(ctl_exit[ctl_n - 1]);
        f77_begin_blk(ctl_else[ctl_n - 1]);
        ctl_else[ctl_n - 1] = -1;
        goto done;
    }

    if (f77_starts("ENDDO") && f77_name_tail(5)) {
        /* fort370: END DO [name] closes the innermost unlabelled DO;
         * with the label a labelled DO names, it is that DO's terminal
         * statement (and closed with the label, below, where a named
         * DO's name is checked) */
        char *nm;
        nm = f77_name_tail(5);
        if (ctl_n > f77_ctl_base && ctl_kind[ctl_n - 1] == F77_CTL_DO && ctl_label[ctl_n - 1] == -1) {
            f77_cname_match(ctl_n - 1, nm, "END DO");
            f77_close_top_do();
        } else if (ctl_n > f77_ctl_base && ctl_kind[ctl_n - 1] == F77_CTL_DO &&
                   lx_stmt_label >= 0 && ctl_label[ctl_n - 1] == lx_stmt_label) {
            if (!ctl_name[ctl_n - 1][0] && nm[0]) f77_cname_match(ctl_n - 1, nm, "END DO");
        } else
            f77_error("END DO without DO");
        goto done;
    }
    if (f77_is_dowhile()) { f77_open_dowhile(0); goto done; }
    if (f77_is_doforever()) { f77_open_dowhile(1); goto done; }

    if (f77_starts("ENDIF")) {
        char *nm;
        if (ctl_n == 0 || ctl_kind[ctl_n - 1] != F77_CTL_IF) {
            f77_error("ENDIF without IF");
            goto done;
        }
        if ((nm = f77_name_tail(5)) == 0) { f77_error("unexpected text after END IF"); goto done; }
        f77_cname_match(ctl_n - 1, nm, "END IF");
        ctl_n = ctl_n - 1;
        if (lx_stmt_label >= 0) {
            /* a label the unit knew before the IF was named out there;
             * and whoever names it from here on is out there too */
            int q;
            for (q = f77_label_base; q < f77_nlabel; q++)
                if (f77_lnum[q] == lx_stmt_label) {
                    if (q < ctl_lab0[ctl_n]) f77_deleted(F77_DEL_ENDIF);
                    f77_lendif[q] = 1;
                }
        }
        f77_goto_blk(ctl_exit[ctl_n]);
        if (ctl_else[ctl_n] >= 0) {
            /* No ELSE arm: the false edge falls straight through. */
            f77_begin_blk(ctl_else[ctl_n]);
            f77_goto_blk(ctl_exit[ctl_n]);
        }
        f77_begin_blk(ctl_exit[ctl_n]);
        goto done;
    }

    if ((n = f77_starts("GOTO")) != 0) {
        f77_scan_from(n);
        if (lx_t == T_LP) {
            /* Computed GOTO: GOTO (l1, l2, ...) [,] e -- jump to the
             * e'th label, fall through when e is outside [1, n].  One
             * unsigned compare covers both ends (e-1 underflows), and
             * the dispatch itself is a jump table, the machinery
             * switch statements already proved. */
            int targets[64];
            int nt;
            int v;
            int b_tab;
            int b_next;
            nt = 0;
            f77_tok();
            for (;;) {
                if (lx_t != T_ICON) { f77_error("computed GOTO needs statement labels"); goto done; }
                if (nt >= 64) { f77_error("too many labels in computed GOTO"); goto done; }
                targets[nt] = f77_label_blk(lex_ival);
                nt = nt + 1;
                f77_tok();
                if (lx_t != T_COMMA) break;
                f77_tok();
            }
            if (lx_t != T_RP) { f77_error("expected ) in computed GOTO"); goto done; }
            f77_tok();
            if (lx_t == T_COMMA) f77_tok();
            v = f77_expr();
            v = f77_cvt(v, &ex_hi, ex_ty, TY_INT);
            v = hi_emit(HI_ADDI, TY_INT, v, -1, -1, NULL);
            b_tab = hir_new_block();
            b_next = hir_new_block();
            c = hi_emit(HI_SGTU, TY_INT, f77_iconst(nt), v, 0, NULL);
            hi_emit(HI_BRC, TY_VOID, c, b_tab, b_next, NULL);
            f77_cur_blk_live = 0;
            f77_begin_blk(b_tab);
            hi_emit_jmptab(v, b_next, targets, nt);
            f77_cur_blk_live = 0;
            f77_begin_blk(b_next);
            goto done;
        }
        if (lx_t == T_NAME) {
            /* Assigned GOTO: GO TO v [, (l1, l2, ...)].  A compare
             * chain over the listed labels, or over every label this
             * unit ASSIGNs when there is no list; the last candidate
             * is taken unconditionally (the standard leaves a value
             * outside the list undefined). */
            int labs[64];
            int nl;
            int i;
            int v;
            int s;
            f77_deleted("the assigned GO TO");
            s = f77_sym(lex_name);
            v = f77_load_sym(s);
            v = f77_cvt(v, &ex_hi, ex_ty, TY_INT);
            f77_tok();
            if (lx_t == T_COMMA) f77_tok();
            nl = 0;
            if (lx_t == T_LP) {
                f77_tok();
                for (;;) {
                    if (lx_t != T_ICON) { f77_error("assigned GOTO needs statement labels"); goto done; }
                    if (nl < 64) { labs[nl] = lex_ival; nl = nl + 1; }
                    f77_tok();
                    if (lx_t != T_COMMA) break;
                    f77_tok();
                }
                if (lx_t != T_RP) { f77_error("expected ) in assigned GOTO"); goto done; }
                f77_tok();
            } else {
                for (i = 0; i < f77_nasg; i++) {
                    if (f77_asg_unit[i] != f77_text_unit()) continue;
                    if (f77_find_format(f77_asg_lab[i]) >= 0) continue;
                    if (nl < 64) { labs[nl] = f77_asg_lab[i]; nl = nl + 1; }
                }
            }
            if (nl == 0) { f77_error("assigned GOTO has no candidate labels"); goto done; }
            for (i = 0; i + 1 < nl; i++) {
                int b_next;
                c = hi_emit(HI_SEQ, TY_INT, v, f77_iconst(labs[i]), 0, NULL);
                b_next = hir_new_block();
                hi_emit(HI_BRC, TY_VOID, c, f77_label_blk(labs[i]), b_next, NULL);
                f77_cur_blk_live = 0;
                f77_begin_blk(b_next);
            }
            f77_goto_blk(f77_label_blk(labs[nl - 1]));
            goto done;
        }
        if (lx_t != T_ICON) { f77_error("GOTO needs a label"); goto done; }
        f77_goto_blk(f77_label_blk(lex_ival));
        f77_tok();
        goto done;
    }

    if ((n = f77_starts("STOP")) != 0) {
        int v;
        int cb;
        int r;
        f77_scan_from(n);
        v = (lx_t == T_ICON) ? f77_iconst(lex_ival) : f77_iconst(0);
        /* STOP 'text': the text on standard error, as PAUSE writes its
         * own (F77 11.12: it is to be accessible); it was dropped.
         * STOP n says its n in the exit status. */
        if (lx_t == T_SCON && f77_cur_blk_live) {
            int args[2];
            args[0] = hi_emit(HI_SADDR, HL_ADDR_TY, -1, -1, lex_sidx, NULL);
            args[1] = f77_iconst(lex_slen);
            f77_call_i("f77_stop", 2, args);
        }
        if (lx_t == T_ICON || lx_t == T_SCON) f77_tok();   /* STOP n, STOP 'text' */
        if (f77_cur_blk_live) {
            /* Process exit, not a function return -- STOP in a
             * SUBROUTINE must terminate the program (GitHub #20). */
            cb = h_ncarg;
            f77_carg(v, 0);
            r = hi_emit(HI_CALL, TY_INT, -1, -1, 1, "exit");
            h_cbase[r] = cb; f77_dtf_after(r);
            hi_emit(HI_RET, TY_INT, v, -1, 0, NULL);
        }
        f77_cur_blk_live = 0;
        goto done;
    }

    if ((n = f77_starts("ENDFILE")) != 0) {   /* must precede the END match */
        f77_stmt_position(n, "ENDFILE", "f77_endfile");
        goto done;
    }

    if (f77_is_unit_end() || f77_is_contains()) {
        /* Falling off END (or CONTAINS, which ends the body) returns like RETURN does -- a FUNCTION hands
         * back its result variable.  This emitted a bare `return 0`
         * for years: every direct caller was spliced inline and read
         * the variable itself, so only a FUNCTION reached through a
         * dummy procedure ever executed the out-of-line body. */
        f77_emit_return();
        f77_cur_blk_live = 0;
        goto done;
    }

    f77_error("unrecognised statement");

done:
    /* Text left over after a statement's handler is text it
     * did not understand.  Ignored, it was ignored without a word:
     * INTEGER N/9000/, LEN/30000/ lost both values and every name after
     * them.  A statement that already reported an error is left be. */
    if (lx_t != T_EOF && f77_nerr == nerr0) f77_error("unexpected text after the statement");
    if (f77_dtp_n) f77_dtf_flush();
    if (ctl_n == ctl_n0 + 1) strcpy(ctl_name[ctl_n - 1], cname);
    /* If this statement carried a label that closes one or more DO
     * loops, close them now -- the terminal statement is part of the
     * loop body and has just been emitted. */
    if (lx_stmt_label >= 0) {
        lab = lx_stmt_label;
        if (dterm && f77_nerr == nerr0 && ctl_n > f77_ctl_base &&
            ctl_kind[ctl_n - 1] == F77_CTL_DO && ctl_label[ctl_n - 1] == lab) {
            char m[96];
            sprintf(m, "%s cannot end DO %d: CONTINUE can", dterm, lab);
            f77_error(m);
        }
        f77_close_do(lab);
    }
}

#endif
