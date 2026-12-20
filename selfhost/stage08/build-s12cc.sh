#!/usr/bin/env bash
set -euo pipefail

# Build cc.s32x: the stage08 compiler.
# Uses: Stage 07 cc.s32x (compiler), Stage 07 s32-as.s32x (assembler),
#       Stage 07 s32-ld.s32x (linker).
#
# Two-phase build:
#   Phase 1: stage07 compiles s12cc.c + libc → gen1 (tree-walk ABI)
#   Phase 2: gen1 recompiles libc → stage08 libc (HIR/SSA ABI, r11-r28 callee-saved)
#
# gen1 (cc.s32x) uses tree-walk ABI internally but its codegen produces
# HIR/SSA ABI code.  Programs compiled by gen1 must link against gen1-compiled
# libc to avoid register clobbering (stage07 bootstrap libc may differ).
# Deposits cc.s32x and libc objects in the script's directory.

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
SELFHOST_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
ROOT_DIR="$(cd "$SELFHOST_DIR/.." && pwd)"
if git -C "$SCRIPT_DIR" rev-parse --show-toplevel >/dev/null 2>&1; then
    ROOT_DIR="$(git -C "$SCRIPT_DIR" rev-parse --show-toplevel)"
fi

EMU="${SELFHOST_EMU:-}"
if [[ -z "$EMU" ]]; then
    # Stage08 policy (and the reason for the strict rule):
    # Stage00 deliberately symlinks s32-emu → slow32-dbt (when present) as the
    # single point of control for the entire bootstrap chain.  Therefore stage08
    # scripts must not do their own auto-detection of dbt or slow32-fast.
    # Respect SELFHOST_EMU for explicit override; otherwise just use whatever
    # stage00/s32-emu points at.
    EMU="$SELFHOST_DIR/stage00/s32-emu"
fi

STAGE7_CC="$SELFHOST_DIR/stage07/cc.s32x"
STAGE7_AS="$SELFHOST_DIR/stage07/s32-as.s32x"
STAGE7_LD="$SELFHOST_DIR/stage07/s32-ld.s32x"

LIBC_DIR="$SCRIPT_DIR/libc"
CRT0_SRC="$SCRIPT_DIR/crt0.s"
MMIO_NO_START_SRC="$SCRIPT_DIR/mmio_no_start.s"
OUT_EXE="$SCRIPT_DIR/cc.s32x"

for f in "$EMU" "$STAGE7_CC" "$STAGE7_AS" "$STAGE7_LD" \
         "$CRT0_SRC" "$MMIO_NO_START_SRC" \
         "$SCRIPT_DIR/s12cc.c" "$SCRIPT_DIR/c_lexer_gen.c" \
         "$SCRIPT_DIR/ast.h" "$SCRIPT_DIR/parser.h" "$SCRIPT_DIR/sema.h" \
         "$SCRIPT_DIR/optimize.h" "$SCRIPT_DIR/pp.h" \
         "$SCRIPT_DIR/hir.h" "$SCRIPT_DIR/hir_lower.h" "$SCRIPT_DIR/hir_alias.h" "$SCRIPT_DIR/hir_ssa.h" \
         "$SCRIPT_DIR/hir_opt.h" "$SCRIPT_DIR/hir_licm.h" \
         "$SCRIPT_DIR/hir_burg.h" "$SCRIPT_DIR/hir_regalloc.h" \
         "$SCRIPT_DIR/hir_codegen.h"; do
    [[ -f "$f" ]] || { echo "Missing: $f" >&2; exit 1; }
done

WORKDIR="$(mktemp -d /tmp/stage08-build.XXXXXX)"
trap 'rm -rf "$WORKDIR"' EXIT

cd "$ROOT_DIR"

compile() {
    local src="$1" asm="$2" log="$3"
    set +e
    timeout "${SELFHOST_TIMEOUT:-1200}" "$EMU" "$STAGE7_CC" "$src" "$asm" >"$log" 2>&1
    local rc=$?
    set -e
    if [[ "$rc" -ne 0 && "$rc" -ne 96 ]]; then
        echo "s12cc failed (rc=$rc): $src" >&2
        tail -n 40 "$log" >&2
        return 1
    fi
    [[ -s "$asm" ]] || { echo "s12cc produced no output: $src" >&2; return 1; }
}

assemble() {
    local src="$1" obj="$2" log="$3"
    set +e
    timeout "${SELFHOST_TIMEOUT:-1200}" "$EMU" "$STAGE7_AS" "$src" "$obj" >"$log" 2>&1
    local rc=$?
    set -e
    if [[ "$rc" -ne 0 && "$rc" -ne 96 ]]; then
        echo "assemble failed (rc=$rc): $src" >&2
        tail -n 40 "$log" >&2
        return 1
    fi
    [[ -s "$obj" ]] || { echo "assemble produced no output: $src" >&2; return 1; }
}

link_exe() {
    local log="$1"
    shift
    set +e
    timeout "${SELFHOST_TIMEOUT:-1200}" "$EMU" "${LINK_LD:-$STAGE7_LD}" "$@" >"$log" 2>&1
    local rc=$?
    set -e
    if [[ "$rc" -ne 0 && "$rc" -ne 96 ]]; then
        echo "link failed (rc=$rc)" >&2
        tail -n 40 "$log" >&2
        return 1
    fi
}

# --- Build runtime objects ---
echo "[1/4] Assemble runtime"
assemble "$CRT0_SRC" "$WORKDIR/crt0.s32o" "$WORKDIR/crt0.log"
assemble "$MMIO_NO_START_SRC" "$WORKDIR/mmio_no_start.s32o" "$WORKDIR/mmio_no_start.log"

BUILTINS64_SRC="$SCRIPT_DIR/builtins64.s"
BUILTINS64_OBJ=""
if [[ -f "$BUILTINS64_SRC" ]]; then
    assemble "$BUILTINS64_SRC" "$WORKDIR/builtins64.s32o" "$WORKDIR/builtins64.log"
    BUILTINS64_OBJ="$WORKDIR/builtins64.s32o"
fi

BUILTINS_FP64_SRC="$SCRIPT_DIR/builtins_fp64.s"
BUILTINS_FP64_OBJ=""
if [[ -f "$BUILTINS_FP64_SRC" ]]; then
    assemble "$BUILTINS_FP64_SRC" "$WORKDIR/builtins_fp64.s32o" "$WORKDIR/builtins_fp64.log"
    BUILTINS_FP64_OBJ="$WORKDIR/builtins_fp64.s32o"
fi

# --- Build libc (compiled by stage07 s12cc) ---
echo "[2/4] Build libc"
LIBC_OBJS=""
# printf_varargs: the assembler built below prints its numbers with fprintf
for name in string_extra string_more ctype convert stdio malloc posix_fs posix_time posix_math posix_proc printf_varargs; do
    compile "$LIBC_DIR/${name}.c" "$WORKDIR/${name}.s" "$WORKDIR/${name}.cc.log"
    assemble "$WORKDIR/${name}.s" "$WORKDIR/${name}.s32o" "$WORKDIR/${name}.as.log"
    LIBC_OBJS="$LIBC_OBJS $WORKDIR/${name}.s32o"
done
compile "$LIBC_DIR/start.c" "$WORKDIR/start.s" "$WORKDIR/start.cc.log"
assemble "$WORKDIR/start.s" "$WORKDIR/start.s32o" "$WORKDIR/start.as.log"

# --- Compile compiler with stage07 compiler ---
# span forever in the [6/6] smoke.  Build the stage08 assembler (its
# own .s is stage07 output, so stage07 tools may build it) and use it
# for everything gen1 compiles.  Same rule as run-tests.sh's
# fixed-point gate: stage08 codegen requires stage08 tool features.
STAGE8_AS="$WORKDIR/g1-s32-as.s32x"
"$EMU" "$STAGE7_CC" "-I$SCRIPT_DIR/include" "$SCRIPT_DIR/tools/s32-as.c" "$WORKDIR/g1-s32-as.s" >"$WORKDIR/g1-s32-as.cc.log" 2>&1   # the tools are C against stage08's <stdio.h>
assemble "$WORKDIR/g1-s32-as.s" "$WORKDIR/g1-s32-as.s32o" "$WORKDIR/g1-s32-as.as.log"
"$EMU" "$STAGE7_LD" -o "$STAGE8_AS" --mmio 64K \
    "$WORKDIR/crt0.s32o" "$WORKDIR/g1-s32-as.s32o" "$WORKDIR/start.s32o" \
    "$WORKDIR/mmio_no_start.s32o" "$WORKDIR/builtins64.s32o" "$WORKDIR/builtins_fp64.s32o" \
    $LIBC_OBJS >"$WORKDIR/g1-s32-as.ld.log" 2>&1
[[ -s "$STAGE8_AS" ]] || { echo "failed to build stage08 assembler for gen1 output" >&2; exit 1; }

# And the stage08 linker, the same way: cc.s32x is linked with
# --heap-size max (the heap from the end of its data to the MMIO window
# under the stack).  Its per-function tables grow on the heap, and
# stage07's linker leaves a fixed 64MB gap.
STAGE8_LD="$WORKDIR/g1-s32-ld.s32x"
"$EMU" "$STAGE7_CC" "-I$SCRIPT_DIR/include" "$SCRIPT_DIR/tools/s32-ld.c" "$WORKDIR/g1-s32-ld.s" >"$WORKDIR/g1-s32-ld.cc.log" 2>&1
assemble "$WORKDIR/g1-s32-ld.s" "$WORKDIR/g1-s32-ld.s32o" "$WORKDIR/g1-s32-ld.as.log"
"$EMU" "$STAGE7_LD" -o "$STAGE8_LD" --mmio 64K \
    "$WORKDIR/crt0.s32o" "$WORKDIR/g1-s32-ld.s32o" "$WORKDIR/start.s32o" \
    "$WORKDIR/mmio_no_start.s32o" "$WORKDIR/builtins64.s32o" "$WORKDIR/builtins_fp64.s32o" \
    $LIBC_OBJS >"$WORKDIR/g1-s32-ld.ld.log" 2>&1
[[ -s "$STAGE8_LD" ]] || { echo "failed to build stage08 linker for cc.s32x" >&2; exit 1; }

assemble_gen1() {
    local src="$1" obj="$2" log="$3"
    # set +e around the run: under -e a failing assembler ended the script
    # on the spot, before the message below could say which file it was
    set +e
    timeout "${SELFHOST_TIMEOUT:-1200}" "$EMU" "$STAGE8_AS" "$src" "$obj" >"$log" 2>&1
    local rc=$?
    set -e
    if [[ $rc -ne 0 ]]; then
        echo "assemble (stage08 as) failed (rc=$rc): $src" >&2
        tail -n 5 "$log" >&2
        return 1
    fi
    [[ -s "$obj" ]] || { echo "assemble produced no output: $src" >&2; return 1; }
}
echo "[3/4] Compile compiler"
compile "$SCRIPT_DIR/s12cc.c" "$WORKDIR/s12cc.s" "$WORKDIR/s12cc.cc.log"
# the stage07 assembler caps BSS at 16MB; the compiler's tables pass that now, so its own
# assembly goes through the gen1 stage08 assembler (built above, stage07 output still)
assemble_gen1 "$WORKDIR/s12cc.s" "$WORKDIR/s12cc.s32o" "$WORKDIR/s12cc.as.log"

# --- Link cc.s32x ---
echo "[4/6] Link cc.s32x (gen1, tree-walk ABI)"
LINK_LD="$STAGE8_LD" link_exe "$WORKDIR/link.log" -o "$OUT_EXE" --mmio 64K --heap-size max --stack-size 16M --mem-size 1G \
    "$WORKDIR/crt0.s32o" "$WORKDIR/s12cc.s32o" "$WORKDIR/start.s32o" \
    "$WORKDIR/mmio_no_start.s32o" \
    $BUILTINS64_OBJ $BUILTINS_FP64_OBJ $LIBC_OBJS
[[ -s "$OUT_EXE" ]] || { echo "link failed" >&2; exit 1; }

echo "  gen1: $OUT_EXE ($(wc -c < "$OUT_EXE") bytes)"

# --- Phase 2: Recompile libc with gen1 (HIR/SSA ABI) ---
# gen1's codegen uses r11-r28 as callee-saved registers.  Programs compiled by gen1
# must link against gen1-compiled libc to get a consistent ABI.

compile_gen1() {
    local src="$1" asm="$2" log="$3"
    shift 3
    set +e
    timeout "${SELFHOST_TIMEOUT:-1200}" "$EMU" "$OUT_EXE" "$@" "$src" "$asm" >"$log" 2>&1
    local rc=$?
    set -e
    if [[ "$rc" -ne 0 && "$rc" -ne 96 ]]; then
        echo "gen1 compile failed (rc=$rc): $src" >&2
        tail -n 40 "$log" >&2
        return 1
    fi
    [[ -s "$asm" ]] || { echo "gen1 produced no output: $src" >&2; return 1; }
}

echo "[5/6] Recompile libc with gen1 (HIR/SSA ABI)"
LIBC_OUT_DIR="$SCRIPT_DIR/lib"
mkdir -p "$LIBC_OUT_DIR"
# posix_more.c was split (GitHub issue 65); drop the old object so
# `ls lib/*.s32o` archives do not define access twice.
rm -f "$LIBC_OUT_DIR/posix_more.s32o"

# gen1's codegen (fallthrough-chain layout) emits single-bcond branch
# shapes and relies on assembler relaxation for targets beyond +-4096
# bytes.  stage07's s32-as predates relaxation and silently wraps the
# displacement -- dtoa_r got a truncated branch and snprintf("%f")

# string_std, stdlib_std, stdio_std: the rest of <string.h>, <stdlib.h> and
# <stdio.h> (selfhost ISSUES-75).  Phase 2 only, like string_case and qsort:
# nothing the compiler or the tools call.
for name in string_extra string_more ctype convert stdio malloc posix_fs posix_time posix_proc string_case qsort math_hw string_std stdlib_std stdio_std system termios envp; do
    compile_gen1 "$LIBC_DIR/${name}.c" "$WORKDIR/g1_${name}.s" "$WORKDIR/g1_${name}.cc.log"
    assemble_gen1 "$WORKDIR/g1_${name}.s" "$LIBC_OUT_DIR/${name}.s32o" "$WORKDIR/g1_${name}.as.log"
done
# -mlong-calls: the runtime's one call into the program (main) forms
# the address, since a program may put more than a jal's +/-1MB between
# its main and the libc behind it (SQLite built by stage08 does).
compile_gen1 "$LIBC_DIR/start.c" "$WORKDIR/g1_start.s" "$WORKDIR/g1_start.cc.log" -mlong-calls
assemble_gen1 "$WORKDIR/g1_start.s" "$LIBC_OUT_DIR/start.s32o" "$WORKDIR/g1_start.as.log"
# printf: David Gay's dtoa + the enhanced printf family, the SAME
# sources the clang runtime builds — %f/%e/%g and width flags print
# byte-identically across the two libcs.  Gay's config knobs
# (Omit_Private_Memory / No_Hex_NaN / NO_ERRNO / Bad_float_h) dodge
# host-dialect corners without touching his source.  This replaces
# printf_varargs.c in the gen1 lib (the phase-1 compiler binary keeps
# the small printf; it never prints floats).
RUNTIME_DIR="$ROOT_DIR/runtime"
DTOA_FLAGS="-DIEEE_8087 -DOmit_Private_Memory -DBad_float_h -DUSE_LOCALE -DNO_LOCALE_CACHE"   # errno and NAN(...), LC_NUMERIC's radix, since 2026-11-01
compile_gen1 "$RUNTIME_DIR/dtoa.c" "$WORKDIR/g1_dtoa.s" "$WORKDIR/g1_dtoa.cc.log"     $DTOA_FLAGS "-I$SCRIPT_DIR/include"
assemble_gen1 "$WORKDIR/g1_dtoa.s" "$LIBC_OUT_DIR/dtoa.s32o" "$WORKDIR/g1_dtoa.as.log"
compile_gen1 "$RUNTIME_DIR/printf_enhanced.c" "$WORKDIR/g1_pe.s" "$WORKDIR/g1_pe.cc.log"     -DS32_PRINTF_LOCALE "-I$SCRIPT_DIR/include"
assemble_gen1 "$WORKDIR/g1_pe.s" "$LIBC_OUT_DIR/printf_enhanced.s32o" "$WORKDIR/g1_pe.as.log"
compile_gen1 "$RUNTIME_DIR/convert.c" "$WORKDIR/g1_convert_rt.s" "$WORKDIR/g1_convert_rt.cc.log"     "-I$SCRIPT_DIR/include"
assemble_gen1 "$WORKDIR/g1_convert_rt.s" "$LIBC_OUT_DIR/convert_rt.s32o" "$WORKDIR/g1_convert_rt.as.log"
# sscanf / strtoll / strtoull for SQLite's shell (stage08 compiles them as they are)
compile_gen1 "$RUNTIME_DIR/sscanf.c" "$WORKDIR/g1_sscanf.s" "$WORKDIR/g1_sscanf.cc.log"     "-I$SCRIPT_DIR/include"
assemble_gen1 "$WORKDIR/g1_sscanf.s" "$LIBC_OUT_DIR/sscanf.s32o" "$WORKDIR/g1_sscanf.as.log"
compile_gen1 "$RUNTIME_DIR/convert_extra.c" "$WORKDIR/g1_convert_extra.s" "$WORKDIR/g1_convert_extra.cc.log"     "-I$SCRIPT_DIR/include"
assemble_gen1 "$WORKDIR/g1_convert_extra.s" "$LIBC_OUT_DIR/convert_extra.s32o" "$WORKDIR/g1_convert_extra.as.log"
compile_gen1 "$LIBC_DIR/strtod.c" "$WORKDIR/g1_strtod.s" "$WORKDIR/g1_strtod.cc.log"     "-I$SCRIPT_DIR/include"
# strerror, and mktime / strftime / asctime / ctime / difftime: one source
# for this library and the clang runtime (ISSUES-75), so a program says the
# same thing whichever compiler built it; regression/run-libc-differential.sh
# holds both builds to the host's C library.
compile_gen1 "$RUNTIME_DIR/strerror.c" "$WORKDIR/g1_strerror.s" "$WORKDIR/g1_strerror.cc.log"     "-I$SCRIPT_DIR/include"
assemble_gen1 "$WORKDIR/g1_strerror.s" "$LIBC_OUT_DIR/strerror.s32o" "$WORKDIR/g1_strerror.as.log"
# getopt / getopt_long, the same way (tapemgr wanted getopt_long)
compile_gen1 "$RUNTIME_DIR/getopt.c" "$WORKDIR/g1_getopt.s" "$WORKDIR/g1_getopt.cc.log"     "-I$SCRIPT_DIR/include"
assemble_gen1 "$WORKDIR/g1_getopt.s" "$LIBC_OUT_DIR/getopt.s32o" "$WORKDIR/g1_getopt.as.log"
# setenv and the rest of what POSIX adds, the same way
compile_gen1 "$RUNTIME_DIR/posix_env.c" "$WORKDIR/g1_posix_env.s" "$WORKDIR/g1_posix_env.cc.log"     "-I$SCRIPT_DIR/include"
assemble_gen1 "$WORKDIR/g1_posix_env.s" "$LIBC_OUT_DIR/posix_env.s32o" "$WORKDIR/g1_posix_env.as.log"
compile_gen1 "$RUNTIME_DIR/getpid.c" "$WORKDIR/g1_getpid.s" "$WORKDIR/g1_getpid.cc.log"     "-I$SCRIPT_DIR/include"
assemble_gen1 "$WORKDIR/g1_getpid.s" "$LIBC_OUT_DIR/getpid.s32o" "$WORKDIR/g1_getpid.as.log"
compile_gen1 "$RUNTIME_DIR/time_std.c" "$WORKDIR/g1_time_std.s" "$WORKDIR/g1_time_std.cc.log"     -DS32_LOCALE_STRFTIME "-I$SCRIPT_DIR/include"
assemble_gen1 "$WORKDIR/g1_time_std.s" "$LIBC_OUT_DIR/time_std.s32o" "$WORKDIR/g1_time_std.as.log"
# setjmp / longjmp: the clang runtime's, as it stands -- hand-written
# assembly that saves the registers a callee keeps, which are the same
# r11-r28 under both compilers.
assemble_gen1 "$RUNTIME_DIR/setjmp.s" "$LIBC_OUT_DIR/setjmp.s32o" "$WORKDIR/g1_setjmp.as.log"
# The math library: musl's libm, the clang runtime's too (runtime/libm,
# runtime/Makefile).  Each musl source is compiled through a stub of two
# #includes that puts compat.h ahead of it; errno.c is the public face
# (math_errhandling == MATH_ERRNO).  The square roots are math_hw.c's
# hardware ones; fabs and fabsf are musl's here (posix_math.c's fabs, and
# math_soft.c, are gone from this library).  slow32-dbt hot-swaps math
# functions by name where it has native versions.
LIBM_DIR="$RUNTIME_DIR/libm"
LIBM_FLAGS="-I$SCRIPT_DIR/include -I$LIBM_DIR -I$LIBM_DIR/musl/src/math -I$LIBM_DIR/musl/src/internal -I$LIBM_DIR/musl/arch/generic -I$LIBM_DIR/include"
while read -r f; do
    b="${f%.c}"
    printf '#include "compat.h"\n#include "musl/src/math/%s"\n' "$f" > "$WORKDIR/m_${b}.c"
    compile_gen1 "$WORKDIR/m_${b}.c" "$WORKDIR/g1_m_${b}.s" "$WORKDIR/g1_m_${b}.cc.log" $LIBM_FLAGS
    assemble_gen1 "$WORKDIR/g1_m_${b}.s" "$LIBC_OUT_DIR/m_${b}.s32o" "$WORKDIR/g1_m_${b}.as.log"
done < "$LIBM_DIR/sources.txt"
# <complex.h>'s functions, musl's too (mc_<file>, as the runtime names them)
while read -r f; do
    b="${f%.c}"
    printf '#include "compat.h"\n#include "musl/src/complex/%s"\n' "$f" > "$WORKDIR/mc_${b}.c"
    compile_gen1 "$WORKDIR/mc_${b}.c" "$WORKDIR/g1_mc_${b}.s" "$WORKDIR/g1_mc_${b}.cc.log" $LIBM_FLAGS
    assemble_gen1 "$WORKDIR/g1_mc_${b}.s" "$LIBC_OUT_DIR/mc_${b}.s32o" "$WORKDIR/g1_mc_${b}.as.log"
done < "$LIBM_DIR/complex_sources.txt"
for name in errno legacy nan; do
    compile_gen1 "$LIBM_DIR/${name}.c" "$WORKDIR/g1_m_${name}.s" "$WORKDIR/g1_m_${name}.cc.log" "-I$SCRIPT_DIR/include"
    assemble_gen1 "$WORKDIR/g1_m_${name}.s" "$LIBC_OUT_DIR/m_${name}.s32o" "$WORKDIR/g1_m_${name}.as.log"
done
# the wide characters (runtime/wchar.c, wctype.c, wcs.c, wstdio.c), and
# the locales: the clang runtime's locale.c and locale_state.c ("C",
# "POSIX", "C.UTF-8", the locale objects, nl_langinfo), with
# locale_none.c standing in for locales.s32o (runtime/locale_impl.h)
rm -f "$LIBC_OUT_DIR/locale_c.s32o"
for name in assert inttypes quick_exit timespec_get wchar wctype wcs wstdio locale locale_state locale_none complex_rt; do
    compile_gen1 "$RUNTIME_DIR/${name}.c" "$WORKDIR/g1_${name}.s" "$WORKDIR/g1_${name}.cc.log" "-I$SCRIPT_DIR/include"
    assemble_gen1 "$WORKDIR/g1_${name}.s" "$LIBC_OUT_DIR/${name}.s32o" "$WORKDIR/g1_${name}.as.log"
done
# The 53 named locales with libutf's collation (runtime/locales.c), as the
# clang runtime has them: an object beside the library, not in it, for a
# program to link ahead of it (and --rodata-size 2M: the collation tables
# are most of a megabyte).  Not in lib/, whose every object goes into the
# kit's archive -- there it would race locale_none.s32o for the symbols.
compile_gen1 "$RUNTIME_DIR/locales.c" "$WORKDIR/g1_locales.s" "$WORKDIR/g1_locales.cc.log" "-I$SCRIPT_DIR/include" "-I$RUNTIME_DIR/utf/include"
assemble_gen1 "$WORKDIR/g1_locales.s" "$SCRIPT_DIR/locales.s32o" "$WORKDIR/g1_locales.as.log"
compile_gen1 "$RUNTIME_DIR/strtof.c" "$WORKDIR/g1_strtof.s" "$WORKDIR/g1_strtof.cc.log"     "-I$SCRIPT_DIR/include"
assemble_gen1 "$WORKDIR/g1_strtof.s" "$LIBC_OUT_DIR/strtof.s32o" "$WORKDIR/g1_strtof.as.log"
compile_gen1 "$RUNTIME_DIR/fenv.c" "$WORKDIR/g1_fenv.s" "$WORKDIR/g1_fenv.cc.log"     "-I$SCRIPT_DIR/include"
assemble_gen1 "$WORKDIR/g1_fenv.s" "$LIBC_OUT_DIR/fenv.s32o" "$WORKDIR/g1_fenv.as.log"
rm -f "$LIBC_OUT_DIR/math_soft.s32o" "$LIBC_OUT_DIR/posix_math.s32o"
compile_gen1 "$RUNTIME_DIR/math_cordic.c" "$WORKDIR/g1_math_cordic.s" "$WORKDIR/g1_math_cordic.cc.log"     "-I$SCRIPT_DIR/include"
assemble_gen1 "$WORKDIR/g1_math_cordic.s" "$LIBC_OUT_DIR/math_cordic.s32o" "$WORKDIR/g1_math_cordic.as.log"
assemble_gen1 "$WORKDIR/g1_strtod.s" "$LIBC_OUT_DIR/strtod.s32o" "$WORKDIR/g1_strtod.as.log"
rm -f "$LIBC_OUT_DIR/printf_varargs.s32o"

# Runtime asm objects are ABI-neutral (hand-written assembly)
cp "$WORKDIR/crt0.s32o" "$LIBC_OUT_DIR/crt0.s32o"
cp "$WORKDIR/mmio_no_start.s32o" "$LIBC_OUT_DIR/mmio_no_start.s32o"
if [[ -n "$BUILTINS64_OBJ" ]]; then
    cp "$BUILTINS64_OBJ" "$LIBC_OUT_DIR/builtins64.s32o"
fi
if [[ -n "$BUILTINS_FP64_OBJ" ]]; then
    cp "$BUILTINS_FP64_OBJ" "$LIBC_OUT_DIR/builtins_fp64.s32o"
fi

echo "[6/6] Verify gen1 + gen1-libc"
# Quick smoke test: gen1 compiles a program that calls strcmp (libc function),
# verifying the ABI is consistent (r11-r28 preserved across calls).
cat > "$WORKDIR/smoke.c" <<'SMOKE_EOF'
int strcmp(char *a, char *b);
int snprintf(char *buf, unsigned int size, const char *fmt, ...);
int main(void) {
    char b[40];
    if (strcmp("hello", "hello") != 0) return 1;
    if (strcmp("abc", "abd") == 0) return 2;
    /* %f through Gay dtoa + printf_enhanced (the gen1 lib's printf) */
    snprintf(b, 40, "%f|%g|%08x", 2.5, 0.001220703125, 255);
    if (strcmp(b, "2.500000|0.0012207|000000ff") != 0) return 3;
    return 0;
}
SMOKE_EOF

compile_gen1 "$WORKDIR/smoke.c" "$WORKDIR/smoke.s" "$WORKDIR/smoke.cc.log"
assemble "$WORKDIR/smoke.s" "$WORKDIR/smoke.s32o" "$WORKDIR/smoke.as.log"
SMOKE_B64=""
if [[ -f "$LIBC_OUT_DIR/builtins64.s32o" ]]; then
    SMOKE_B64="$LIBC_OUT_DIR/builtins64.s32o"
fi
SMOKE_BFP64=""
if [[ -f "$LIBC_OUT_DIR/builtins_fp64.s32o" ]]; then
    SMOKE_BFP64="$LIBC_OUT_DIR/builtins_fp64.s32o"
fi
link_exe "$WORKDIR/smoke.link.log" -o "$WORKDIR/smoke.s32x" --mmio 64K \
    "$LIBC_OUT_DIR/crt0.s32o" "$WORKDIR/smoke.s32o" "$LIBC_OUT_DIR/start.s32o" \
    "$LIBC_OUT_DIR/mmio_no_start.s32o" \
    $SMOKE_B64 $SMOKE_BFP64 \
    "$LIBC_OUT_DIR/string_extra.s32o" "$LIBC_OUT_DIR/string_more.s32o" \
    "$LIBC_OUT_DIR/ctype.s32o" "$LIBC_OUT_DIR/convert.s32o" \
    "$LIBC_OUT_DIR/stdio.s32o" "$LIBC_OUT_DIR/malloc.s32o" \
    "$LIBC_OUT_DIR/dtoa.s32o" "$LIBC_OUT_DIR/printf_enhanced.s32o" \
    "$LIBC_OUT_DIR/convert_rt.s32o" "$LIBC_OUT_DIR/wchar.s32o" \
    "$LIBC_OUT_DIR/locale_state.s32o" "$LIBC_OUT_DIR/locale_none.s32o"

set +e
timeout "${SELFHOST_TIMEOUT:-1200}" "$EMU" "$WORKDIR/smoke.s32x" > "$WORKDIR/smoke.out" 2>&1
SMOKE_RC=$?
set -e

if [[ "$SMOKE_RC" -eq 0 || "$SMOKE_RC" -eq 96 ]]; then
    echo "  smoke test: PASS"
else
    echo "  smoke test: FAIL (rc=$SMOKE_RC)" >&2
    cat "$WORKDIR/smoke.out" >&2
    exit 1
fi

echo "OK: $OUT_EXE ($(wc -c < "$OUT_EXE") bytes)"
echo "    lib/ contains gen1-compiled libc objects (HIR/SSA ABI)"
