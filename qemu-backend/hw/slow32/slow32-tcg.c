#include "qemu/osdep.h"

#include "qapi/error.h"
#include "hw/core/boards.h"
#include "hw/core/loader.h"
#include "system/memory.h"
#include "system/system.h"
#include "qemu/error-report.h"
#include "qemu/units.h"
#include "qemu/bswap.h"
#include "qemu/log.h"
#include <math.h>
#include "target/slow32/cpu.h"
#include "target/slow32/mmio.h"
#include "qom/object.h"

#define TYPE_SLOW32_MACHINE "slow32-tcg-machine"
OBJECT_DECLARE_SIMPLE_TYPE(Slow32MachineState, SLOW32_MACHINE)

typedef struct Slow32MachineState {
    MachineState parent_obj;
    MemoryRegion ram;
    uint64_t ram_bytes;     /* -m, or the executable's mem_size when larger */
} Slow32MachineState;

typedef struct QEMU_PACKED Slow32XHeader {
    uint32_t magic;
    uint16_t version;
    uint8_t endian;
    uint8_t machine;
    uint32_t entry;
    uint32_t nsections;
    uint32_t sec_offset;
    uint32_t str_offset;
    uint32_t str_size;
    uint32_t flags;
    uint32_t code_limit;
    uint32_t rodata_limit;
    uint32_t data_limit;
    uint32_t stack_base;
    uint32_t mem_size;
    uint32_t heap_base;
    uint32_t stack_end;
    uint32_t mmio_base;
} Slow32XHeader;

typedef struct QEMU_PACKED Slow32XSection {
    uint32_t name_offset;
    uint32_t type;
    uint32_t vaddr;
    uint32_t offset;
    uint32_t size;
    uint32_t mem_size;
    uint32_t flags;
} Slow32XSection;

#define S32X_MAGIC 0x53333258
#define S32_MACHINE_SLOW32 0x32
#define S32X_FLAG_W_XOR_X    0x0001u
#define S32X_FLAG_MMIO       0x0080u

#define S32_SEC_SYMTAB       0x0021u
#define S32_SEC_STRTAB       0x0022u

/* Symbol entry (16 bytes), matches s32o_symbol_t in s32_formats.h */
typedef struct QEMU_PACKED Slow32Symbol {
    uint32_t name_offset;
    uint32_t value;
    uint16_t section;
    uint8_t  type;
    uint8_t  binding;
    uint32_t size;
} Slow32Symbol;

/* Wrapper functions for C99 classification macros (not addressable) */
static int host_isnan(double x) { return isnan(x) ? 1 : 0; }
static int host_isinf(double x) { return isinf(x) ? 1 : 0; }
static int host_isfinite(double x) { return isfinite(x) ? 1 : 0; }

/* Math function interception table: maps symbol names to host libm functions */
static const struct {
    const char *name;
    void       *host_fn;
    uint8_t     sig;
} slow32_math_table[] = {
    /*
     * Not sqrt, sqrtf, fabs or fabsf: the guest's are one instruction
     * (FSQRT, FABS), and its sqrt also sets EDOM for a negative argument.
     */
    /* f32 unary: float fn(float) */
    { "sinf",      (void *)(uintptr_t)sinf,      SLOW32_SIG_F32_F32 },
    { "cosf",      (void *)(uintptr_t)cosf,      SLOW32_SIG_F32_F32 },
    { "tanf",      (void *)(uintptr_t)tanf,      SLOW32_SIG_F32_F32 },
    { "asinf",     (void *)(uintptr_t)asinf,     SLOW32_SIG_F32_F32 },
    { "acosf",     (void *)(uintptr_t)acosf,     SLOW32_SIG_F32_F32 },
    { "atanf",     (void *)(uintptr_t)atanf,     SLOW32_SIG_F32_F32 },
    { "sinhf",     (void *)(uintptr_t)sinhf,     SLOW32_SIG_F32_F32 },
    { "coshf",     (void *)(uintptr_t)coshf,     SLOW32_SIG_F32_F32 },
    { "tanhf",     (void *)(uintptr_t)tanhf,     SLOW32_SIG_F32_F32 },
    { "expf",      (void *)(uintptr_t)expf,      SLOW32_SIG_F32_F32 },
    { "logf",      (void *)(uintptr_t)logf,      SLOW32_SIG_F32_F32 },
    { "log10f",    (void *)(uintptr_t)log10f,    SLOW32_SIG_F32_F32 },
    { "ceilf",     (void *)(uintptr_t)ceilf,     SLOW32_SIG_F32_F32 },
    { "floorf",    (void *)(uintptr_t)floorf,    SLOW32_SIG_F32_F32 },
    { "roundf",    (void *)(uintptr_t)roundf,    SLOW32_SIG_F32_F32 },
    { "truncf",    (void *)(uintptr_t)truncf,    SLOW32_SIG_F32_F32 },
    /* f64 unary: double fn(double) */
    { "sin",       (void *)(uintptr_t)sin,       SLOW32_SIG_F64_F64 },
    { "cos",       (void *)(uintptr_t)cos,       SLOW32_SIG_F64_F64 },
    { "tan",       (void *)(uintptr_t)tan,       SLOW32_SIG_F64_F64 },
    { "asin",      (void *)(uintptr_t)asin,      SLOW32_SIG_F64_F64 },
    { "acos",      (void *)(uintptr_t)acos,      SLOW32_SIG_F64_F64 },
    { "atan",      (void *)(uintptr_t)atan,      SLOW32_SIG_F64_F64 },
    { "sinh",      (void *)(uintptr_t)sinh,      SLOW32_SIG_F64_F64 },
    { "cosh",      (void *)(uintptr_t)cosh,      SLOW32_SIG_F64_F64 },
    { "tanh",      (void *)(uintptr_t)tanh,      SLOW32_SIG_F64_F64 },
    { "exp",       (void *)(uintptr_t)exp,       SLOW32_SIG_F64_F64 },
    { "log",       (void *)(uintptr_t)log,       SLOW32_SIG_F64_F64 },
    { "log10",     (void *)(uintptr_t)log10,     SLOW32_SIG_F64_F64 },
    { "ceil",      (void *)(uintptr_t)ceil,      SLOW32_SIG_F64_F64 },
    { "floor",     (void *)(uintptr_t)floor,     SLOW32_SIG_F64_F64 },
    { "round",     (void *)(uintptr_t)round,     SLOW32_SIG_F64_F64 },
    { "trunc",     (void *)(uintptr_t)trunc,     SLOW32_SIG_F64_F64 },
    /* f32 binary: float fn(float, float) */
    { "fmodf",     (void *)(uintptr_t)fmodf,     SLOW32_SIG_F32_F32_F32 },
    { "powf",      (void *)(uintptr_t)powf,      SLOW32_SIG_F32_F32_F32 },
    { "atan2f",    (void *)(uintptr_t)atan2f,    SLOW32_SIG_F32_F32_F32 },
    { "copysignf", (void *)(uintptr_t)copysignf, SLOW32_SIG_F32_F32_F32 },
    /* f64 binary: double fn(double, double) */
    { "fmod",      (void *)(uintptr_t)fmod,      SLOW32_SIG_F64_F64_F64 },
    { "pow",       (void *)(uintptr_t)pow,       SLOW32_SIG_F64_F64_F64 },
    { "atan2",     (void *)(uintptr_t)atan2,     SLOW32_SIG_F64_F64_F64 },
    { "copysign",  (void *)(uintptr_t)copysign,  SLOW32_SIG_F64_F64_F64 },
    /* float/int mixed */
    { "ldexpf",    (void *)(uintptr_t)ldexpf,    SLOW32_SIG_F32_F32_I32 },
    { "ldexp",     (void *)(uintptr_t)ldexp,     SLOW32_SIG_F64_F64_I32 },
    /* Pointer-out */
    { "frexpf",    (void *)(uintptr_t)frexpf,    SLOW32_SIG_F32_F32_IPTR },
    { "frexp",     (void *)(uintptr_t)frexp,     SLOW32_SIG_F64_F64_IPTR },
    { "modff",     (void *)(uintptr_t)modff,     SLOW32_SIG_F32_F32_FPTR },
    { "modf",      (void *)(uintptr_t)modf,      SLOW32_SIG_F64_F64_DPTR },
    /* Int-returning classification functions */
    { "isnan",     (void *)(uintptr_t)host_isnan,     SLOW32_SIG_I32_F64 },
    { "isinf",     (void *)(uintptr_t)host_isinf,     SLOW32_SIG_I32_F64 },
    { "isfinite",  (void *)(uintptr_t)host_isfinite,  SLOW32_SIG_I32_F64 },
};

/*
 * Scan the .s32x section table for SYMTAB/STRTAB sections, parse the
 * symbol table, and populate env->intrinsic_* fields for known library
 * functions.  This enables the TCG translator to emit native helper
 * calls instead of translating the guest implementation.
 */
static void slow32_load_intrinsics(Slow32CPU *cpu, FILE *f,
                                   const Slow32XHeader *hdr)
{
    CPUSlow32State *env = &cpu->env;
    uint32_t symtab_offset = 0, symtab_size = 0;
    uint32_t sym_strtab_offset = 0, sym_strtab_size = 0;

    if (fseek(f, hdr->sec_offset, SEEK_SET) != 0) {
        return;
    }

    for (uint32_t i = 0; i < hdr->nsections; i++) {
        Slow32XSection sec;
        if (fread(&sec, sizeof(sec), 1, f) != 1) {
            return;
        }
        if (sec.type == S32_SEC_SYMTAB) {
            symtab_offset = sec.offset;
            symtab_size = sec.size;
        } else if (sec.type == S32_SEC_STRTAB) {
            /* Distinguish symbol STRTAB from section name STRTAB */
            if (sec.vaddr == 0 && sec.mem_size == 0 &&
                sec.offset != hdr->str_offset) {
                sym_strtab_offset = sec.offset;
                sym_strtab_size = sec.size;
            }
        }
    }

    if (symtab_offset == 0 || sym_strtab_offset == 0 || symtab_size == 0) {
        return;
    }

    /* Read symbol string table */
    g_autofree char *sym_str = g_malloc(sym_strtab_size);
    if (fseek(f, sym_strtab_offset, SEEK_SET) != 0 ||
        fread(sym_str, 1, sym_strtab_size, f) != sym_strtab_size) {
        return;
    }

    /* Read symbol entries */
    uint32_t nsyms = symtab_size / sizeof(Slow32Symbol);
    g_autofree Slow32Symbol *syms = g_malloc(symtab_size);
    if (fseek(f, symtab_offset, SEEK_SET) != 0 ||
        fread(syms, sizeof(Slow32Symbol), nsyms, f) != nsyms) {
        return;
    }

    /* Name variants to match (same as the DBT) */
    static const char *memcpy_names[] = {
        "memcpy", "llvm.memcpy.p0.p0.i32", "llvm.memcpy.p0.p0.i64", NULL
    };
    static const char *memset_names[] = {
        "memset", "llvm.memset.p0.i32", "llvm.memset.p0.i64", NULL
    };
    static const char *memmove_names[] = { "memmove", NULL };
    static const char *strlen_names[] = { "strlen", NULL };
    static const char *memswap_names[] = { "memswap", NULL };

    struct {
        uint32_t *dest;
        const char **names;
    } lookups[] = {
        { &env->intrinsic_memcpy,  memcpy_names },
        { &env->intrinsic_memset,  memset_names },
        { &env->intrinsic_memmove, memmove_names },
        { &env->intrinsic_strlen,  strlen_names },
        { &env->intrinsic_memswap, memswap_names },
    };

    for (size_t k = 0; k < G_N_ELEMENTS(lookups); k++) {
        for (const char **n = lookups[k].names; *n; n++) {
            for (uint32_t i = 0; i < nsyms; i++) {
                /* not a program's own static of that name: the table
                 * names local symbols too, for profiles */
                if (syms[i].binding != 0 &&
                    syms[i].name_offset < sym_strtab_size &&
                    strcmp(&sym_str[syms[i].name_offset], *n) == 0 &&
                    syms[i].value != 0) {
                    *lookups[k].dest = syms[i].value;
                    goto next_lookup;
                }
            }
        }
next_lookup:;
    }

    if (env->intrinsic_memcpy || env->intrinsic_memset ||
        env->intrinsic_memmove || env->intrinsic_strlen ||
        env->intrinsic_memswap) {
        qemu_log("slow32: native intrinsics detected:\n");
        if (env->intrinsic_memcpy) {
            qemu_log("  memcpy:  0x%08x\n", env->intrinsic_memcpy);
        }
        if (env->intrinsic_memset) {
            qemu_log("  memset:  0x%08x\n", env->intrinsic_memset);
        }
        if (env->intrinsic_memmove) {
            qemu_log("  memmove: 0x%08x\n", env->intrinsic_memmove);
        }
        if (env->intrinsic_strlen) {
            qemu_log("  strlen:  0x%08x\n", env->intrinsic_strlen);
        }
        if (env->intrinsic_memswap) {
            qemu_log("  memswap: 0x%08x\n", env->intrinsic_memswap);
        }
    }

    /*
     * Scan for math function symbols: the public names, global ones only
     * (not a program's own static sin).  The C libraries' public functions
     * wrap musl's __musl_<name> and set errno from the result
     * (runtime/libm/errno.c); the stub stands in for the whole wrapper and
     * sets errno by the same rule (helper.c), so binding musl's own names
     * is not needed -- and would put host code inside musl's other
     * functions (ynf calls __musl_sinf), changing their results.
     */
    env->num_math_intercepts = 0;
    env->math_errno_addr = 0;
    for (uint32_t i = 0; i < nsyms; i++) {
        if (syms[i].binding != 0 && syms[i].name_offset < sym_strtab_size &&
            strcmp(&sym_str[syms[i].name_offset], "errno") == 0) {
            env->math_errno_addr = syms[i].value;
            break;
        }
    }
    for (size_t m = 0; m < G_N_ELEMENTS(slow32_math_table); m++) {
        if (env->num_math_intercepts >= SLOW32_MAX_MATH_INTERCEPTS) {
            break;
        }
        for (uint32_t i = 0; i < nsyms; i++) {
            if (syms[i].binding != 0 &&
                syms[i].name_offset < sym_strtab_size &&
                strcmp(&sym_str[syms[i].name_offset],
                       slow32_math_table[m].name) == 0 &&
                syms[i].value != 0) {
                int idx = env->num_math_intercepts++;
                env->math_intercepts[idx].guest_addr = syms[i].value;
                env->math_intercepts[idx].host_fn =
                    slow32_math_table[m].host_fn;
                env->math_intercepts[idx].sig = slow32_math_table[m].sig;
                break;
            }
        }
    }

    if (env->num_math_intercepts > 0) {
        qemu_log("slow32: math intercepts: %d functions\n",
                 env->num_math_intercepts);
    }
}

static bool slow32_load_s32x(Slow32MachineState *sms, MachineState *machine,
                             Slow32CPU *cpu, FILE *f, Error **errp)
{
    Slow32XHeader hdr;
    if (fread(&hdr, sizeof(hdr), 1, f) != 1) {
        error_setg(errp, "Unable to read .s32x header");
        return false;
    }

    if (hdr.version != 1 || hdr.machine != S32_MACHINE_SLOW32) {
        error_setg(errp, "Unsupported .s32x header (version=%u machine=0x%02x)",
                   hdr.version, hdr.machine);
        return false;
    }

    /* the other engines' ceiling and message (s32x_loader.h); past it the
     * RAM was sized from -m alone, and "machine has 256MB" blamed -m */
    if (hdr.mem_size > 0x80000000u) {
        error_setg(errp,
                   "Executable needs 0x%08X bytes of address space; "
                   "at most 0x80000000 (2GB) here", hdr.mem_size);
        return false;
    }
    if (hdr.mem_size == 0 || hdr.mem_size > sms->ram_bytes) {
        error_setg(errp,
                   "Executable requests %u bytes but machine has %zu bytes",
                   hdr.mem_size, (size_t)sms->ram_bytes);
        return false;
    }

    /* fresh anonymous RAM is zero already; clearing 2GB of it would only
     * make the host commit it */
    uint8_t *ram = memory_region_get_ram_ptr(&sms->ram);

    g_autofree char *strtab = NULL;
    if (hdr.str_size) {
        strtab = g_malloc(hdr.str_size);
        if (fseek(f, hdr.str_offset, SEEK_SET) != 0 ||
            fread(strtab, 1, hdr.str_size, f) != hdr.str_size) {
            error_setg(errp, "Unable to read .s32x string table");
            return false;
        }
    }

    if (fseek(f, hdr.sec_offset, SEEK_SET) != 0) {
        error_setg(errp, "Unable to seek to .s32x section table");
        return false;
    }

    for (uint32_t i = 0; i < hdr.nsections; ++i) {
        Slow32XSection sec;
        if (fread(&sec, sizeof(sec), 1, f) != 1) {
            error_setg(errp, "Unable to read .s32x section %u", i);
            return false;
        }

        if (sec.mem_size == 0) {
            continue;
        }

        if (sec.vaddr > hdr.mem_size ||
            sec.mem_size > hdr.mem_size - sec.vaddr ||
            sec.mem_size < sec.size) {
            error_setg(errp, "Section %u exceeds memory layout", i);
            return false;
        }

        long table_pos = ftell(f);
        if (sec.size && sec.offset) {
            if (fseek(f, sec.offset, SEEK_SET) != 0) {
                error_setg(errp, "Unable to seek to section %u payload", i);
                return false;
            }
            uint8_t *dest = ram + sec.vaddr;
            if (fread(dest, 1, sec.size, f) != sec.size) {
                error_setg(errp, "Unable to read section %u payload", i);
                return false;
            }
        }
        if (sec.mem_size > sec.size) {
            memset(ram + sec.vaddr + sec.size, 0, sec.mem_size - sec.size);
        }
        if (table_pos >= 0 && fseek(f, table_pos, SEEK_SET) != 0) {
            error_setg(errp, "Unable to resume section table walk");
            return false;
        }
    }

    /* An entry outside the code makes the file invalid (SPEC 6.1): refuse
     * it, status 1, as the other engines do, not fault at the first fetch. */
    if (hdr.entry >= hdr.code_limit) {
        error_setg(errp, "Invalid entry point 0x%08X outside code segment [0, 0x%08X)",
                   hdr.entry, hdr.code_limit);
        return false;
    }

    CPUSlow32State *env = &cpu->env;
    env->pc = hdr.entry;
    env->next_pc = hdr.entry;
    env->stack_top = hdr.stack_base ? hdr.stack_base : SLOW32_DEFAULT_STACK_TOP;
    env->stack_end = hdr.stack_end;
    env->regs[SLOW32_REG_SP] = env->stack_top;
    env->code_limit = hdr.code_limit;
    env->rodata_limit = hdr.rodata_limit;
    env->data_limit = hdr.data_limit;
    env->heap_base = hdr.heap_base ? hdr.heap_base : hdr.data_limit;
    env->mem_size = hdr.mem_size ? hdr.mem_size : (uint32_t)sms->ram_bytes;
    env->layout_defined = true;
    env->mmio_base = (hdr.flags & S32X_FLAG_MMIO) ? hdr.mmio_base : 0;
    slow32_mmio_reconfigure(cpu);

    return true;
}

static void slow32_parse_cmdline(MachineState *machine, Slow32CPU *cpu)
{
    const char *cmdline = machine->kernel_cmdline;
    const char *kernel = machine->kernel_filename;

    /*
     * Build argv[] for the guest. The kernel filename becomes argv[0],
     * and the -append arguments become argv[1..n].
     */
    int extra_argc = 0;
    char **extra_argv = NULL;
    GError *gerr = NULL;

    if (cmdline && *cmdline) {
        if (!g_shell_parse_argv(cmdline, &extra_argc, &extra_argv, &gerr)) {
            warn_report("Failed to parse kernel cmdline: %s", gerr->message);
            g_error_free(gerr);
            extra_argc = 0;
            extra_argv = NULL;
        }
    }

    /* Build combined argv: [kernel_filename, extra_argv...] */
    int argc = 1 + extra_argc;
    char **argv = g_new0(char *, argc + 1);

    argv[0] = g_strdup(kernel ? kernel : "");
    for (int i = 0; i < extra_argc; i++) {
        argv[1 + i] = g_strdup(extra_argv[i]);
    }
    argv[argc] = NULL;

    slow32_mmio_set_args(cpu, argc, argv);

    g_strfreev(argv);
    g_strfreev(extra_argv);
}

static bool slow32_load_kernel(Slow32MachineState *sms, MachineState *machine,
                               Slow32CPU *cpu, Error **errp)
{
    if (!machine->kernel_filename) {
        return true;
    }

    FILE *f = fopen(machine->kernel_filename, "rb");
    if (!f) {
        error_setg(errp, "Unable to open kernel image '%s'",
                   machine->kernel_filename);
        return false;
    }

    uint32_t magic;
    if (fread(&magic, sizeof(magic), 1, f) != 1) {
        fclose(f);
        error_setg(errp, "Unable to read kernel header");
        return false;
    }

    if (magic != cpu_to_le32(S32X_MAGIC)) {
        fclose(f);
        error_setg(errp, "Invalid .s32x magic: 0x%08x (expected 0x%08x)",
                   le32_to_cpu(magic), S32X_MAGIC);
        return false;
    }

    fseek(f, 0, SEEK_SET);
    bool ok = slow32_load_s32x(sms, machine, cpu, f, errp);

    if (ok) {
        /* Re-read header for intrinsic symbol scanning */
        Slow32XHeader hdr;
        fseek(f, 0, SEEK_SET);
        if (fread(&hdr, sizeof(hdr), 1, f) == 1) {
            slow32_load_intrinsics(cpu, f, &hdr);
        }
    }

    fclose(f);

    if (ok) {
        slow32_parse_cmdline(machine, cpu);
    }

    return ok;
}

static void slow32_machine_init(MachineState *machine)
{
    /* Endianness check: SLOW-32 is Little-Endian and this emulator
     * relies on host endianness for memory access performance. */
    {
        uint32_t test = 1;
        if (*(uint8_t *)&test != 1) {
            error_report("This emulator only supports Little-Endian host platforms.");
            exit(EXIT_FAILURE);
        }
    }

    Slow32MachineState *sms = SLOW32_MACHINE(machine);
    MemoryRegion *system_memory = get_system_memory();
    Error *err = NULL;

    /* The executable says how much address space it needs (the linker
     * adds the parts up, at least 256MB; at most 2GB): RAM is that, or
     * -m when -m asks for more. */
    sms->ram_bytes = machine->ram_size;
    if (machine->kernel_filename) {
        FILE *kf = fopen(machine->kernel_filename, "rb");
        Slow32XHeader kh;
        if (kf) {
            if (fread(&kh, sizeof(kh), 1, kf) == 1 &&
                le32_to_cpu(kh.magic) == S32X_MAGIC &&
                le32_to_cpu(kh.mem_size) <= 0x80000000u &&
                le32_to_cpu(kh.mem_size) > sms->ram_bytes) {
                sms->ram_bytes = le32_to_cpu(kh.mem_size);
            }
            fclose(kf);
        }
    }
    memory_region_init_ram(&sms->ram, NULL,
                           "slow32.ram", sms->ram_bytes, &error_fatal);
    memory_region_add_subregion(system_memory, 0, &sms->ram);

    /* Wire guest DEBUG / MMIO console to the first serial chardev if any. */
    if (serial_hd(0)) {
        slow32_console_open(serial_hd(0));
    }

    if (!machine->cpu_type) {
        machine->cpu_type = TYPE_SLOW32_CPU;
    }
    CPUState *cs = cpu_create(machine->cpu_type);
    Slow32CPU *cpu = SLOW32_CPU(cs);

    if (!slow32_load_kernel(sms, machine, cpu, &err)) {
        error_report_err(err);
        exit(EXIT_FAILURE);
    }
}

static void slow32_machine_class_init(ObjectClass *oc, const void *data)
{
    MachineClass *mc = MACHINE_CLASS(oc);

    mc->desc = "Minimal Slow32 TCG reference machine";
    mc->init = slow32_machine_init;
    mc->default_cpu_type = TYPE_SLOW32_CPU;
    mc->default_ram_size = 256 * MiB;
    mc->ignore_memory_transaction_failures = true;
    /*
     * Do not auto-create a default serial (which becomes "null" under
     * -display none). Guest console falls back to host stdout unless the
     * user passes -serial / -nographic.
     */
    mc->no_serial = true;
}

static void slow32_machine_instance_init(Object *obj)
{
}

static const TypeInfo slow32_machine_type = {
    .name = TYPE_SLOW32_MACHINE,
    .parent = TYPE_MACHINE,
    .instance_size = sizeof(Slow32MachineState),
    .instance_init = slow32_machine_instance_init,
    .class_init = slow32_machine_class_init,
};

static void slow32_machine_register_types(void)
{
    type_register_static(&slow32_machine_type);
}

type_init(slow32_machine_register_types);
