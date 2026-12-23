// SLOW-32 DBT: the function tier, experimental (docs/plans/dbt-function-tier.md).
//
// S32_TIER=lib names a shared library that tools/lifter/tier.py built for
// one program: whole guest functions as host code.  The DBT enters each at
// its guest address through a hook stub that calls it directly, with the
// register file and guest memory; the function leaves r1 and r2 and
// returns.  A guest function it calls that is not in the library runs in
// the DBT, nested (dbt_tier_callout in dbt.c).  arm64 and x86-64, and
// only where the host can load a library: DBT_TIER is 0 elsewhere (the
// DBTs stage08's cross compilers build, which have no dlopen and no host
// setjmp), and S32_TIER is then refused.  DBT_FTIER says the same of
// S32_FTIER, the DBT's own tier, which writes arm64 code only, for now.

#ifndef DBT_TIER_H
#define DBT_TIER_H

#if defined(__aarch64__) || defined(__x86_64__)
#if __has_include(<dlfcn.h>)
#define DBT_TIER 1
#endif
#endif
#ifndef DBT_TIER
#define DBT_TIER 0
#endif
#if DBT_TIER && defined(__aarch64__)
#define DBT_FTIER 1
#else
#define DBT_FTIER 0
#endif

#include <stdint.h>
#include "cpu_state.h"

// The library's descriptor, `s32_tier` (tier.py writes it).
typedef struct {
    uint32_t guest_addr;
    void (*fn)(uint32_t *regs, uint8_t *mem);
    const char *name;
} s32_tier_entry_t;

typedef struct {
    uint32_t version;          // 2: the callout takes guest memory first
    uint32_t code_hash;        // FNV-1a of guest memory [0, code_limit)
    uint32_t code_limit;
    uint32_t count;
    const s32_tier_entry_t *entries;
    uint64_t (**callout)(uint8_t *mem, uint32_t pc, uint32_t a3, uint32_t a4, uint32_t a5, uint32_t a6,
                         uint32_t a7, uint32_t a8, uint32_t sp, uint32_t r9, uint32_t r10);
    void (**mmio)(void);
} s32_tier_desc_t;

// Load the library and add its functions to cpu->hooks (as tier hooks:
// tier_fn set, never declining).  Says why on stderr and loads nothing
// when the library is not for this program.  Returns the count.
int dbt_tier_load(dbt_cpu_state_t *cpu, const char *path,
                  uint64_t (*callout)(uint8_t *, uint32_t, uint32_t, uint32_t, uint32_t, uint32_t,
                                      uint32_t, uint32_t, uint32_t, uint32_t, uint32_t),
                  void (*mmio)(void));

// Why neither tier may take anything from this program, or NULL.  Both
// keep a caller's callee-saved values in host registers, and drop saves:
//  - a C++ unwinder reads them from the register file and the frames;
//  - a collector that scans the stack for pointers does not find them;
//  - a program that switches stacks breaks the nesting of host frames.
const char *dbt_tier_unfit(dbt_cpu_state_t *cpu, const char *const *sym_name, const uint32_t *sym_value, uint32_t nsyms);

// The DBT's own function tier (ftier.c, ftier_a64.c): translate the
// functions SPEC names (name,name or 0xADDR) that pass the shape check,
// and add them to cpu->hooks with tier_resumes set.  Calls out go to
// callout(pc), the arguments in cpu->regs; *deopts counts the returns
// to the blocks partway.  Returns the count.
int dbt_ftier_load(dbt_cpu_state_t *cpu, const char *const *sym_name, const uint32_t *sym_value,
                   uint32_t nsyms, const char *spec,
                   uint64_t (*callout)(uint32_t), void (*fault)(uint32_t pc, uint32_t addr),
                   uint32_t guard_lo, uint32_t guard_hi, uint32_t *deopts,
                   uint64_t (*finish)(uint32_t pc, uint32_t sp),
                   uint64_t (*native)(uint32_t pc, uint32_t a3, uint32_t a4, uint32_t a5, uint32_t sp),
                   uint64_t (*hook)(uint32_t def, uint32_t decline_pc),
                   bool guarded, bool verbose);
// S32_FTIER=jit[:N]: dbt_ftier_load sets the counters up and returns 1;
// when one runs out (dbt_ftier_wanted) the dispatcher calls this, which
// translates the functions that have become warm and returns their
// entries, for dbt_ftier_patch_entry
int dbt_ftier_jit_wave(dbt_cpu_state_t *cpu, const uint32_t **added);
int dbt_ftier_jit_taken(int *waves, uint64_t *osrs);  // the functions the waves translated; waves; entries at loop heads
// S32_FTIER=bg[:N]: the same, but a second thread translates; this installs
// what it has finished and gives it the next.  Stop it before the program's
// memory goes.
void dbt_ftier_stop(void);
bool dbt_ftier_osr_only(uint32_t pc);
bool dbt_ftier_osr(dbt_cpu_state_t *cpu, uint32_t pc, uint32_t *next);
// A fault at host_pc in the tier's code: the guest pc, and the address
// from the host registers x[0..31] (false when host_pc is not an access)
bool dbt_ftier_where(uintptr_t host_pc, const uint64_t *x, uint32_t *pc, uint32_t *addr);

#endif
