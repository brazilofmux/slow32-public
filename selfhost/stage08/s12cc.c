/* s12cc.c -- Stage 12 C compiler
 *
 * Phase 1 narrow spike: int arithmetic, if/while, function calls.
 * Ragel lexer → recursive-descent parser → AST → tree-walk codegen.
 *
 * Usage: s12cc [-I dir] [-D name[=value]] input.c output.s
 *
 * Compiled by stage03 s32-cc.
 */

#include "c_lexer_gen.c"

/* --- I/O from libc (stdio.c) --- */
int read(int fd, char *buf, int len);
int open(char *path, int flags);
int close(int fd);

#include "pp.h"
#include "ast.h"
#include "parser.h"
#include "sema.h"
#include "optimize.h"
#include "hir.h"
#include "hir_lower.h"
#include "hir_alias.h"
#include "hir_ssa.h"
#include "hir_opt.h"
#include "hir_licm.h"
#include "hir_burg.h"
#include "hir_regalloc.h"
#include "hir_codegen.h"

static void print_burg_top_ops(int topn) {
    int used[BG_OP_SZ];
    int i;
    int r;
    int best;
    int bestc;

    i = 0;
    while (i < BG_OP_SZ) {
        used[i] = 0;
        i = i + 1;
    }

    fdputs("hir_burg_top_ops:\n", 2);
    r = 0;
    while (r < topn) {
        best = -1;
        bestc = 0;
        i = 0;
        while (i <= BG_MAX_OP) {
            if (!used[i] && bg_stat_sel_op[i] > bestc) {
                best = i;
                bestc = bg_stat_sel_op[i];
            }
            i = i + 1;
        }
        if (best < 0 || bestc <= 0) break;
        used[best] = 1;
        fdputs("  ", 2);
        fdputs(bg_op_name(best), 2);
        fdputs("=", 2);
        fdputuint(2, bestc);
        fdputc(10, 2);
        r = r + 1;
    }
}

static void print_burg_top_patterns(int topn) {
    int used[BG_MAX_PAT];
    int i;
    int r;
    int best;
    int bestc;
    int lnt;
    int rnt;

    i = 0;
    while (i < BG_MAX_PAT) {
        used[i] = 0;
        i = i + 1;
    }

    fdputs("hir_burg_top_pats:\n", 2);
    r = 0;
    while (r < topn) {
        best = -1;
        bestc = 0;
        i = 0;
        while (i < bg_npat) {
            if (!used[i] && bg_stat_sel_pat[i] > bestc) {
                best = i;
                bestc = bg_stat_sel_pat[i];
            }
            i = i + 1;
        }
        if (best < 0 || bestc <= 0) break;
        used[best] = 1;
        lnt = bg_plnt[best];
        rnt = bg_prnt[best];
        fdputs("  #", 2);
        fdputuint(2, best);
        fdputs(" ", 2);
        fdputs(bg_op_name(bg_pop[best]), 2);
        fdputs("(", 2);
        if (lnt < 0) fdputs("_", 2);
        else fdputs(bg_nt_name(lnt), 2);
        fdputs(",", 2);
        if (rnt < 0) fdputs("_", 2);
        else fdputs(bg_nt_name(rnt), 2);
        fdputs(")->", 2);
        fdputs(bg_nt_name(bg_pnt[best]), 2);
        fdputs(" x", 2);
        fdputuint(2, bestc);
        fdputc(10, 2);
        r = r + 1;
    }
}

static void print_iconst_nonimm_top_ops(int topn) {
    int used[BG_OP_SZ];
    int i;
    int r;
    int best;
    int bestc;

    i = 0;
    while (i < BG_OP_SZ) {
        used[i] = 0;
        i = i + 1;
    }

    fdputs("hir_iconst_nonimm_top_ops:\n", 2);
    r = 0;
    while (r < topn) {
        best = -1;
        bestc = 0;
        i = 0;
        while (i <= BG_MAX_OP) {
            if (!used[i] && bg_stat_iconst_nonimm_use_op[i] > bestc) {
                best = i;
                bestc = bg_stat_iconst_nonimm_use_op[i];
            }
            i = i + 1;
        }
        if (best < 0 || bestc <= 0) break;
        used[best] = 1;
        fdputs("  ", 2);
        fdputs(bg_op_name(best), 2);
        fdputs("=", 2);
        fdputuint(2, bestc);
        fdputc(10, 2);
        r = r + 1;
    }
}


/* The optimizer's counters on stderr, for S12CC_STATS: what each pass
 * did over the whole translation unit. */
static void print_stats(void) {
    fdputs("hir_opt: ", 2);
    fdputuint(2, ho_stat_elim);
    fdputs(" HIR instructions eliminated, cse=", 2);
    fdputuint(2, ho_stat_cse);
    fdputs(" dse=", 2);
    fdputuint(2, ho_stat_dse);
    fdputs(" slf=", 2);
    fdputuint(2, ho_stat_slf);
    fdputs(" lse=", 2);
    fdputuint(2, ho_stat_lse);
    fdputs("\n", 2);
    fdputs("hir_licm: ", 2);
    fdputuint(2, licm_stat_hoisted);
    fdputs(" instructions hoisted\n", 2);
    fdputs("hir_burg: ", 2);
    fdputuint(2, bg_stat_folded);
    fdputs(" folded, ", 2);
    fdputuint(2, bg_stat_cand);
    fdputs(" cand, rej: uses=", 2);
    fdputuint(2, bg_stat_rej_uses);
    fdputs(" remat=", 2);
    fdputuint(2, bg_stat_rej_remat);
    fdputs(" blk=", 2);
    fdputuint(2, bg_stat_rej_blk);
    fdputs(" cost=", 2);
    fdputuint(2, bg_stat_rej_cost);
    fdputs("\n", 2);
    fdputs("hir_burg_select: total=", 2);
    fdputuint(2, bg_stat_sel_total);
    fdputs(" chain=", 2);
    fdputuint(2, bg_stat_sel_chain);
    fdputs(" imm=", 2);
    fdputuint(2, bg_stat_sel_imm);
    fdputs(" faddr=", 2);
    fdputuint(2, bg_stat_sel_faddr);
    fdputs(" saddr=", 2);
    fdputuint(2, bg_stat_sel_saddr);
    fdputs(" burg_skipped=", 2);
    fdputuint(2, bg_stat_burg_skipped);
    fdputs(" spills=", 2);
    fdputuint(2, ra_stat_spills);
    fdputs(" slots=", 2);
    fdputuint(2, ra_stat_sslots);
    fdputs(" caller=", 2);
    fdputuint(2, ra_stat_caller_used);
    fdputs(" callee=", 2);
    fdputuint(2, ra_stat_callee_used);
    fdputs(" r30=", 2);
    fdputuint(2, ra_stat_r30);
    fdputs(" param_pref=", 2);
    fdputuint(2, ra_stat_param_preferred);
    fdputs(" op_reuse=", 2);
    fdputuint(2, ra_stat_operand_reuse);
    fdputs(" (src2=", 2);
    fdputuint(2, ra_stat_src2_reuse);
    fdputs(")", 2);
    fdputs(" secondary=", 2);
    fdputuint(2, ra_stat_secondary_reuse);
    fdputs(" imm_base=", 2);
    fdputuint(2, ra_stat_imm_base_reuse);
    fdputs("\n", 2);
    fdputs("frame_traffic: reload=", 2);
    fdputuint(2, hcg_stat_reload);
    fdputs(" spill_st=", 2);
    fdputuint(2, hcg_stat_spillst);
    fdputs(" remat=", 2);
    fdputuint(2, hcg_stat_remat);
    fdputs("/", 2);
    fdputuint(2, ra_stat_remat);
    fdputs(" blkreload=", 2);
    fdputuint(2, ra_stat_reload_ins - ra_stat_reload_del);
    fdputs("/", 2);
    fdputuint(2, ra_stat_reload_ins);
    fdputs(" region=", 2);
    fdputuint(2, ra_stat_region);
    fdputs("/", 2);
    fdputuint(2, ra_stat_join);
    fdputs(" csave_restore=", 2);
    fdputuint(2, hcg_stat_csave);
    fdputs(" retpin=", 2);
    fdputuint(2, hcg_stat_retpin);
    fdputs(" frameless=", 2);
    fdputuint(2, hcg_stat_frameless);
    fdputs(" leaf_nolr=", 2);
    fdputuint(2, hcg_stat_leaf_nolr);
    fdputs(" omit_fp=", 2);
    fdputuint(2, hcg_stat_omit_fp);
    fdputs("\n", 2);
    fdputs("inline: splices=", 2);
    fdputuint(2, hl_stat_inlined);
    fdputs(" sel=", 2);
    fdputuint(2, hl_stat_inl_sel);
    fdputs(" direct=", 2);
    fdputuint(2, hl_stat_inl_direct);
    fdputs(" dce_keep=", 2);
    fdputuint(2, cg_stat_dce_keep);
    fdputs(" dce_drop=", 2);
    fdputuint(2, cg_stat_dce_drop);
    fdputs("\n", 2);
    fdputs("hir_imm_sel: add ", 2);
    fdputuint(2, hcg_stat_imm_hit_add);
    fdputs("/", 2);
    fdputuint(2, hcg_stat_imm_opp_add);
    fdputs(" miss=", 2);
    fdputuint(2, hcg_stat_imm_miss_add);
    fdputs(" | sub ", 2);
    fdputuint(2, hcg_stat_imm_hit_sub);
    fdputs("/", 2);
    fdputuint(2, hcg_stat_imm_opp_sub);
    fdputs(" miss=", 2);
    fdputuint(2, hcg_stat_imm_miss_sub);
    fdputs(" | logic ", 2);
    fdputuint(2, hcg_stat_imm_hit_logic);
    fdputs("/", 2);
    fdputuint(2, hcg_stat_imm_opp_logic);
    fdputs(" miss=", 2);
    fdputuint(2, hcg_stat_imm_miss_logic);
    fdputs(" | shift ", 2);
    fdputuint(2, hcg_stat_imm_hit_shift);
    fdputs("/", 2);
    fdputuint(2, hcg_stat_imm_opp_shift);
    fdputs(" miss=", 2);
    fdputuint(2, hcg_stat_imm_miss_shift);
    fdputs(" | cmp ", 2);
    fdputuint(2, hcg_stat_imm_hit_cmp);
    fdputs("/", 2);
    fdputuint(2, hcg_stat_imm_opp_cmp);
    fdputs(" miss=", 2);
    fdputuint(2, hcg_stat_imm_miss_cmp);
    fdputs("\n", 2);
    fdputs("hir_codegen_li: total=", 2);
    fdputuint(2, hcg_stat_li_total);
    fdputs(" small=", 2);
    fdputuint(2, hcg_stat_li_small);
    fdputs(" lui_only=", 2);
    fdputuint(2, hcg_stat_li_lui_only);
    fdputs(" lui_addi=", 2);
    fdputuint(2, hcg_stat_li_lui_addi);
    fdputs(" copy_mov=", 2);
    fdputuint(2, hcg_stat_copy_emit);
    fdputs(" addi0_elide=", 2);
    fdputuint(2, hcg_stat_addi0_elide);
    fdputs(" divrem_pow2=", 2);
    fdputuint(2, hcg_stat_divrem_pow2);
    fdputs(" tailcall=", 2);
    fdputuint(2, hcg_stat_tailcall);
    fdputs(" brc_fuse=", 2);
    fdputuint(2, hcg_stat_brc_fuse);
    fdputs(" br_fallthru=", 2);
    fdputuint(2, hcg_stat_br_fallthru);
    fdputs("\n", 2);
    fdputs("hir_iconst_use: total=", 2);
    fdputuint(2, bg_stat_iconst_total);
    fdputs(" imm_only=", 2);
    fdputuint(2, bg_stat_iconst_imm_only);
    fdputs(" nonimm=", 2);
    fdputuint(2, bg_stat_iconst_nonimm);
    fdputs(" unused=", 2);
    fdputuint(2, bg_stat_iconst_unused);
    fdputs("\n", 2);
    print_iconst_nonimm_top_ops(8);
    print_burg_top_ops(8);
    print_burg_top_patterns(8);
}

int main(int argc, char **argv) {
    int fd;
    int n;
    int i;
    int j;
    int last_slash;
    int argi;
    char *infile;
    char *outfile;
    char *src;
    Node *prog;

    /* Parse arguments: [-I dir] input.c output.s */
    pp_nidirs = 0;
    infile = 0;
    outfile = 0;
    argi = 1;
    while (argi < argc) {
        if (argv[argi][0] == 45 && argv[argi][1] == 73) {  /* "-I" */
            if (argv[argi][2] != 0) {
                /* -Idir (no space) */
                pp_add_idir(argv[argi] + 2);
            } else if (argi + 1 < argc) {
                /* -I dir (with space) */
                argi = argi + 1;
                pp_add_idir(argv[argi]);
            } else {
                fdputs("s12cc: -I names nothing\n", 2);
                return 1;
            }
        } else if (argv[argi][0] == 45 && argv[argi][1] == 68) {  /* "-D" */
            /* -Dname[=value] or -D name[=value]: applied after pp
             * init, below (pp_ndefs is reset there, which would wipe it) */
            if (argv[argi][2] == 0) {
                if (argi + 1 >= argc) {
                    fdputs("s12cc: -D names nothing\n", 2);
                    return 1;
                }
                argi = argi + 1;
            }
        } else if (argv[argi][0] == 45 && argv[argi][1] == 102 && argv[argi][2] == 111 &&
                   argv[argi][3] == 112 && argv[argi][4] == 116 && argv[argi][5] == 61) {
            /* -fopt=MASK: which optimizer passes run (hir_opt.h) */
            ho_mask = 0;
            {
                int k;
                k = 6;
                while (argv[argi][k] >= 48 && argv[argi][k] <= 57) {
                    ho_mask = ho_mask * 10 + (argv[argi][k] - 48);
                    k = k + 1;
                }
            }
        } else if (argv[argi][0] == 45 && argv[argi][1] == 100 && argv[argi][2] == 104 &&
                   argv[argi][3] == 105 && argv[argi][4] == 114 && argv[argi][5] == 61) {
            hd_fn = argv[argi] + 6;     /* -dhir=NAME */
        } else if (strcmp(argv[argi], "-mlong-calls") == 0) {
            cg_long_calls = 1;
        } else if (argv[argi][0] == 45 && argv[argi][1] == 100 && argv[argi][2] == 0) {
            /* "-d" — dump regalloc intervals to stderr (Issue #31 diagnostic) */
            s12cc_dump_intervals = 1;
        } else if (argv[argi][0] == 45 && argv[argi][1] != 0) {
            fdputs("s12cc: unknown option ", 2);
            fdputs(argv[argi], 2);
            fdputc(10, 2);
            return 1;
        } else if (infile == 0) {
            infile = argv[argi];
        } else if (outfile == 0) {
            outfile = argv[argi];
        } else {
            fdputs("s12cc: a third file name: ", 2);
            fdputs(argv[argi], 2);
            fdputc(10, 2);
            return 1;
        }
        argi = argi + 1;
    }

    /* Fallback selfhost headers used by stage08 tests and bootstrap code. */
    pp_add_idir("selfhost/stage08/include");
    pp_add_idir("include");

    if (infile == 0 || outfile == 0) {
        fdputs("Usage: s12cc [-I dir] [-D name[=value]] input.c output.s\n", 2);
        return 1;
    }

    /* Extract source directory for #include resolution */
    pp_set_sdir(infile);

    /* Init preprocessor state */
    pp_ndefs = 0;
    pp_hash_reset();
    pp_skip = 0;
    pp_dep = 0;
    ps_ntypedefs = 0;
    pp_set_source_file(infile);

    /* Apply command-line -D defines now that the table is live. */
    {
        int di2;
        char *dq;
        int deq;
        di2 = 1;
        while (di2 < argc) {
            if (argv[di2][0] != 45 || argv[di2][1] != 68) {
                if (argv[di2][0] == 45 && argv[di2][1] == 73 && argv[di2][2] == 0)
                    di2 = di2 + 1;   /* -I dir: the dir is not an option */
                di2 = di2 + 1;
                continue;
            }
            dq = argv[di2] + 2;
            if (dq[0] == 0) {        /* -D name */
                di2 = di2 + 1;
                dq = argv[di2];
            }
            deq = 0;
            while (dq[deq] != 0 && dq[deq] != 61) deq = deq + 1;
            if (dq[deq] == 61) {
                dq[deq] = 0;
                pp_add_cmdline_def(dq, dq + deq + 1);
            } else {
                pp_add_cmdline_def(dq, "1");   /* -Dname: as #define name 1 */
            }
            di2 = di2 + 1;
        }
    }

    /* Read source file */
    fd = open(infile, 0);
    if (fd < 0) {
        fdputs("s12cc: cannot open input: ", 2);
        fdputs(infile, 2);
        fdputc(10, 2);
        return 1;
    }
    src = pp_slurp(fd, &n);
    close(fd);
    n = pp_phase12(src, n, infile);

    /* Lex + Parse */
    lex_init(src, n);
    /* lex_init copied it into lex_src: this copy goes back to the
     * heap, where SQLite's parse had come within a megabyte of the end. */
    free(src);
    prog = parse_program();

    /* Semantic analysis (type propagation) */
    sema(prog);

    /* Optimize AST */
    optimize(prog);
    sema_check_folds(prog);   /* S12CC_CTY_CHECK=1 only */

    /* Codegen (cg_lbl not reset — parser may have allocated goto labels) */
    cg_olen = 0;
    /* The output is opened before code generation: the emitter flushes
     * its buffer to it whenever the buffer fills. */
    fd = open(outfile, 26);  /* O_WRONLY | O_CREAT | O_TRUNC */
    if (fd < 0) {
        fdputs("s12cc: cannot open output: ", 2);
        fdputs(outfile, 2);
        fdputc(10, 2);
        return 1;
    }
    cg_fd = fd;
    cg_outpath = outfile;
    gen_program(prog);

    /* Write what remains */
    cg_flush();
    close(fd);

    /* The optimizer's counters, when S12CC_STATS asks for them */
    if (getenv("S12CC_STATS")) print_stats();

    return 0;
}
