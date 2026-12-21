// SLOW-32 DBT: the function tier's loader (tier.h).

#include "tier.h"
#if DBT_TIER
#include <dlfcn.h>
#include <stdio.h>
#include <string.h>
#include "hooks.h"

int dbt_tier_load(dbt_cpu_state_t *cpu, const char *path,
                  uint64_t (*callout)(uint8_t *, uint32_t, uint32_t, uint32_t, uint32_t, uint32_t,
                                      uint32_t, uint32_t, uint32_t, uint32_t, uint32_t),
                  void (*mmio)(void))
{
    void *lib = dlopen(path, RTLD_NOW | RTLD_LOCAL);
    if (!lib) {
        fprintf(stderr, "DBT: tier: %s\n", dlerror());
        return 0;
    }
    const s32_tier_desc_t *d = dlsym(lib, "s32_tier");
    if (!d || d->version != 2) {
        fprintf(stderr, "DBT: tier: %s has no version-2 descriptor (rebuild it with tier.py)\n", path);
        dlclose(lib);
        return 0;
    }
    // the library was built from one program; it is wrong for any other
    uint32_t h = 0x811C9DC5u;
    if (d->code_limit != cpu->code_limit) h = ~d->code_hash;
    else
        for (uint32_t i = 0; i < d->code_limit; i++) h = (h ^ cpu->mem_base[i]) * 0x01000193u;
    if (h != d->code_hash) {
        fprintf(stderr, "DBT: tier: %s was built for another program (code %08X, %u bytes; "
                        "this one %08X, %u bytes); running without it\n", path,
                d->code_hash, (unsigned)d->code_limit, h, (unsigned)cpu->code_limit);
        dlclose(lib);
        return 0;
    }
    *d->callout = callout;
    *d->mmio = mmio;
    int n = 0;
    for (uint32_t i = 0; i < d->count && cpu->num_hooks < MAX_HOOKS; i++) {
        uint32_t addr = d->entries[i].guest_addr;
        if (dbt_hook_at(cpu, addr) >= 0) continue;   // a hook of its own wins
        dbt_hook_t *hk = &cpu->hooks[cpu->num_hooks++];
        memset(hk, 0, sizeof *hk);
        hk->guest_addr = addr;
        hk->decline_pc = addr;
        hk->tier_fn = (void *)d->entries[i].fn;
        hk->tier_name = d->entries[i].name;
        if (addr < cpu->hook_lo) cpu->hook_lo = addr;
        if (addr > cpu->hook_hi) cpu->hook_hi = addr;
        n++;
    }
    if ((uint32_t)n < d->count)
        fprintf(stderr, "DBT: tier: %u of %u functions entered (the hook table is full, or hooked)\n",
                (unsigned)n, (unsigned)d->count);
    return n;
}
#endif
