// ftier_x64.c -- the function tier's x86-64 part (ftier.h, ftier.c)
//
// Not written yet: S32_FTIER is refused on x86-64 (DBT_FTIER, tier.h), and
// nothing here runs.  ftier.c is in the build because S32_TIER asks its
// dbt_tier_unfit whether a program is one a tier may take, and it wants
// these to link.  docs/plans/dbt-function-tier.md, "The tiers on x86-64",
// says what is to come and in what order.

#include "ftier.h"

#if DBT_TIER && defined(__x86_64__)

const ft_host_regs_t ft_host_regs = {
    .cs = NULL, .cl = NULL, .ncs = 0, .ncl = 0,
    .want = { -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1,
              -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1 },
};

bool ft_host_keeps_flags(const fi_t *x) { (void)x; return false; }
void *ft_host_compile(fn_t *fn) { (void)fn; return NULL; }
void *ft_host_entry_to_blocks(uint32_t addr, uint32_t args) { (void)addr; (void)args; return NULL; }
void ft_host_patch_call(uint32_t *site, uint32_t op, const uint8_t *to) { (void)site; (void)op; (void)to; }
void ft_host_sync(void) {}

// translate_a64.c has these on arm64: the counters of S32_FTIER=jit
uint32_t *(*dbt_ftier_count_at)(uint32_t pc);
uint32_t *(*dbt_ftier_count_in)(uint32_t pc);
uint32_t dbt_ftier_wanted;
bool dbt_ftier_patch_entry(translate_ctx_t *ctx, uint32_t pc) { (void)ctx; (void)pc; return false; }

#endif
