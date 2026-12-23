#!/usr/bin/env bash
set -euo pipefail

# Stage 08: Full toolchain tests
#
# Tests:
#   1. Build gen1_cc using stage07's cc.s32x (compiler bootstrap)
#   2. Run compiler tests with gen1_cc
#   3. Build tools (s32-as, s32-ar, s32-ld) using stage07's cc.s32x
#   4. End-to-end: gen1_cc + stage08 tools compile/assemble/link/run a program

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
SELFHOST_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
TESTS_DIR="$SCRIPT_DIR/tests"

EMU="${SELFHOST_EMU:-}"
EMU_EXPLICIT=0
KEEP_ARTIFACTS=0
# The fixed-point gate (gen1 -> gen2 -> gen3, gen2 == gen3) is ON by
# default.  It is the only check that has stage08 compile stage08, and it
# was opt-in when GitHub issue 75 shipped: gen1 passed all five normal
# gates -- 82/82 here, the FP differential bit-identical, regression 92/0,
# SQLite byte-identical across 265k lines -- while unable to rebuild
# itself.  --no-fixed-point skips it for quick iteration; --fixed-point is
# kept as a no-op for existing callers.
RUN_FIXED_POINT=1
STRICT_SHAPE=0

choose_default_emu() {
    # Stage08 policy: only SELFHOST_EMU or the minimal trusted stage00/s32-emu.
    # No automatic fast interpreter or DBT.
    local stage0="$SELFHOST_DIR/stage00/s32-emu"
    if [[ -x "$stage0" ]]; then
        printf '%s\n' "$stage0"
        return 0
    fi
    return 1
}

usage() {
    cat <<USAGE
Usage: $0 [--emu <path>] [--keep-artifacts] [--no-fixed-point] [--strict-shape]

  --no-fixed-point   skip the gen2 == gen3 self-rebuild gate (on by default;
                     --fixed-point is accepted and is a no-op)

Stage compiler tests: s12cc compiler + toolchain tests (bootstrapped from stage07)
USAGE
}

while [[ $# -gt 0 ]]; do
    case "$1" in
        --emu)
            shift
            [[ $# -gt 0 ]] || { echo "--emu requires a path" >&2; exit 2; }
            EMU="$1"
            EMU_EXPLICIT=1
            ;;
        --keep-artifacts)
            KEEP_ARTIFACTS=1
            ;;
        --fixed-point)
            RUN_FIXED_POINT=1
            ;;
        --no-fixed-point)
            RUN_FIXED_POINT=0
            ;;
        --strict-shape)
            STRICT_SHAPE=1
            ;;
        -h|--help)
            usage
            exit 0
            ;;
        *)
            echo "Unknown option: $1" >&2
            usage
            exit 2
            ;;
    esac
    shift
done

if [[ "$EMU_EXPLICIT" -eq 0 && -z "$EMU" ]]; then
    EMU="$(choose_default_emu)"
fi

[[ -f "$EMU" ]] || { echo "Missing emulator: $EMU" >&2; exit 1; }

# Shared frontend is also compiled by host CC into cc-x64 / cc-a64.
# stage07 accepts a static used before its definition; clang does not
# (GitHub issue 71).  Skip only when there is no host compiler.
if command -v "${HOSTCC:-cc}" >/dev/null 2>&1; then
    bash "$SELFHOST_DIR/check-host-frontend.sh"
fi

WORKDIR="$(mktemp -d /tmp/selfhost-v2-stage08.XXXXXX)"
if [[ "$KEEP_ARTIFACTS" -eq 0 ]]; then
    trap 'rm -rf "$WORKDIR"' EXIT
fi

# --- Utility functions ---

run_exe() {
    local exe="$1"
    local log="$2"
    shift 2

    local rc=0
    timeout "${SELFHOST_TIMEOUT:-1200}" "$EMU" "$exe" "$@" >"$log" 2>&1 || rc=$?
    if [[ "$rc" -eq 124 ]]; then
        echo "execution timed out: $exe" >&2
        tail -n 60 "$log" >&2
        return 1
    fi
    if grep -Eq "Execute fault|Memory fault|Write out of bounds|Unknown opcode|Unknown instruction|Load fault|Store fault|Execution limit reached" "$log"; then
        echo "execution faulted: $exe" >&2
        tail -n 60 "$log" >&2
        return 1
    fi
    if [[ "$rc" -ne 0 && "$rc" -ne 96 ]]; then
        echo "execution did not halt cleanly: $exe (rc=$rc)" >&2
        tail -n 60 "$log" >&2
        return 1
    fi
}

run_exe_rc() {
    local exe="$1"
    local log="$2"
    shift 2

    local rc=0
    timeout "${SELFHOST_TIMEOUT:-1200}" "$EMU" "$exe" "$@" >"$log" 2>&1 || rc=$?
    if [[ "$rc" -eq 124 ]]; then
        echo "execution timed out: $exe" >&2
        tail -n 60 "$log" >&2
        return 124
    fi
    if grep -Eq "Execute fault|Memory fault|Write out of bounds|Unknown opcode|Unknown instruction|Load fault|Store fault|Execution limit reached" "$log"; then
        echo "execution faulted: $exe" >&2
        tail -n 60 "$log" >&2
        return 125
    fi
    return "$rc"
}

check_noop_addi_self() {
    local asm="$1"
    local tag="$2"
    local log="$WORKDIR/${tag}-shape.log"

    if grep -nE '^[[:space:]]*addi r([0-9]+), r\1, 0$' "$asm" >"$log"; then
        echo "  $tag: FAIL (redundant addi rX, rX, 0)" >&2
        cat "$log" >&2
        return 1
    fi
    return 0
}

# -mlong-calls forms the callee address in r2 then jalr; a plain jal
# only reaches +/-1MB and is what SQLite's 1.2MB library breaks
# (selfhost ISSUES-67 / GitHub issue 42).  start.c's call to main is
# the load-bearing site (crt0, program, library, libc).
check_long_calls() {
    local asm="$1"
    local tag="$2"
    local log="$WORKDIR/${tag}-longcall.log"

    if ! grep -qE '^[[:space:]]*lui r2, %hi\(' "$asm"; then
        echo "  $tag: FAIL (no lui r2, %hi(...) -- -mlong-calls address form)" >&2
        return 1
    fi
    if ! grep -qE '^[[:space:]]*jalr r31, r2, 0$' "$asm"; then
        echo "  $tag: FAIL (no jalr r31, r2, 0 -- -mlong-calls call)" >&2
        return 1
    fi
    if grep -nE '^[[:space:]]*jal r31, [A-Za-z_]' "$asm" >"$log"; then
        echo "  $tag: FAIL (short jal r31, sym -- -mlong-calls not applied)" >&2
        cat "$log" >&2
        return 1
    fi
    return 0
}

check_missed_immediate_ops() {
    local asm="$1"
    local tag="$2"
    local log="$WORKDIR/${tag}-imm-shape.log"

    awk '
    function is_small_imm(v) { return (v >= -2048 && v <= 2047); }
    function is_u12_imm(v) { return (v >= 0 && v <= 4095); }
    function is_shift_imm(v) { return (v >= 0 && v <= 31); }
    function regnum(tok) {
        if (tok ~ /^r[0-9]+$/) return substr(tok, 2) + 0;
        return -1;
    }
    function is_int(tok) { return (tok ~ /^-?[0-9]+$/); }
    BEGIN { have_prev = 0; bad = 0; }
    {
        orig = $0;
        line = $0;
        gsub(",", "", line);
        gsub(/^[[:space:]]+/, "", line);
        n = split(line, t, /[[:space:]]+/);

        if (n == 4 && t[1] == "addi" && regnum(t[2]) >= 0 && t[3] == "r0" && is_int(t[4])) {
            preg = regnum(t[2]);
            pimm = t[4] + 0;
            pline = NR;
            have_prev = 1;
            next;
        }

        if (have_prev && n == 4) {
            op = t[1];
            rd = regnum(t[2]);
            rA = regnum(t[3]);
            rB = regnum(t[4]);
            if (rd >= 0 && rA >= 0 && rB >= 0) {
                if ((op == "and" || op == "or" || op == "xor") &&
                    (rA == preg || rB == preg) && is_u12_imm(pimm)) {
                    printf("%d:%s (from addi at %d)\n", NR, orig, pline);
                    bad = 1;
                } else if ((op == "slt" || op == "sltu") &&
                           rB == preg && is_small_imm(pimm)) {
                    printf("%d:%s (from addi at %d)\n", NR, orig, pline);
                    bad = 1;
                } else if ((op == "sll" || op == "srl" || op == "sra") &&
                           rB == preg && is_shift_imm(pimm)) {
                    printf("%d:%s (from addi at %d)\n", NR, orig, pline);
                    bad = 1;
                }
            }
        }
        have_prev = 0;
    }
    END { exit(bad ? 1 : 0); }
    ' "$asm" >"$log" || {
        if [[ "$STRICT_SHAPE" -eq 1 ]]; then
            echo "  $tag: FAIL (missed immediate opcode shape)" >&2
            cat "$log" >&2
            return 1
        fi
        echo "  $tag: WARN (missed immediate opcode opportunities)" >&2
        cat "$log" >&2
        SHAPE_WARN=$((SHAPE_WARN + 1))
        echo "$tag" >> "$SHAPE_WARN_FILE"
    }
    return 0
}

compile_and_link() {
    local name="$1"
    local src="$2"
    local cc="$3"
    local as="$4"
    local ld="$5"
    local exe="$WORKDIR/${name}.s32x"
    local asm="$WORKDIR/${name}.s"
    local obj="$WORKDIR/${name}.s32o"

    run_exe "$cc" "$WORKDIR/${name}-compile.log" "$src" "$asm"
    if [[ ! -s "$asm" ]]; then
        echo "  $name: FAIL (compile)" >&2
        tail -n 20 "$WORKDIR/${name}-compile.log" >&2
        return 1
    fi
    if [[ "$cc" == "${GEN1_CC_EXE:-}" ]]; then
        check_noop_addi_self "$asm" "$name" || return 1
        check_missed_immediate_ops "$asm" "$name" || return 1
    fi

    run_exe "$as" "$WORKDIR/${name}-assemble.log" "$asm" "$obj"
    if [[ ! -s "$obj" ]]; then
        echo "  $name: FAIL (assemble)" >&2
        tail -n 20 "$WORKDIR/${name}-assemble.log" >&2
        return 1
    fi

    run_exe "$ld" "$WORKDIR/${name}-link.log" \
        -o "$exe" --mmio 64K \
        "$RUNTIME_CRT0" "$obj" "$LIBC_START_OBJ" "$RUNTIME_MMIO_NO_START_OBJ" \
        $BUILTINS64_OBJ $BUILTINS_FP64_OBJ $LIBC_OBJS
    if [[ ! -s "$exe" ]]; then
        echo "  $name: FAIL (link)" >&2
        tail -n 20 "$WORKDIR/${name}-link.log" >&2
        return 1
    fi
    printf '%s' "$exe"
}

# ============================================================
# Step 1: Bootstrap — build runtime/libc using stage07 compiler
# ============================================================
echo "=== Step 1: Bootstrap ==="

STAGE7_CC="$SELFHOST_DIR/stage07/cc.s32x"
AS_EXE="$SELFHOST_DIR/stage07/s32-as.s32x"
LD_EXE="$SELFHOST_DIR/stage07/s32-ld.s32x"

[[ -f "$STAGE7_CC" ]] || { echo "Missing compiler (stage07): $STAGE7_CC" >&2; exit 1; }
[[ -f "$AS_EXE" ]] || { echo "Missing assembler: $AS_EXE" >&2; exit 1; }
[[ -f "$LD_EXE" ]] || { echo "Missing linker: $LD_EXE" >&2; exit 1; }

LIBC_DIR="$SCRIPT_DIR/libc"
CRT0_SRC="$SCRIPT_DIR/crt0.s"
MMIO_NO_START_SRC="$SCRIPT_DIR/mmio_no_start.s"

run_exe "$AS_EXE" "$WORKDIR/crt0.log" "$CRT0_SRC" "$WORKDIR/crt0.s32o"
[[ -s "$WORKDIR/crt0.s32o" ]] || { echo "failed to assemble crt0" >&2; exit 1; }

run_exe "$AS_EXE" "$WORKDIR/mmio_no_start.log" "$MMIO_NO_START_SRC" "$WORKDIR/mmio_no_start.s32o"
[[ -s "$WORKDIR/mmio_no_start.s32o" ]] || { echo "failed to assemble mmio_no_start" >&2; exit 1; }

BUILTINS64_SRC="$SCRIPT_DIR/builtins64.s"
if [[ -f "$BUILTINS64_SRC" ]]; then
    run_exe "$AS_EXE" "$WORKDIR/builtins64.log" "$BUILTINS64_SRC" "$WORKDIR/builtins64.s32o"
    [[ -s "$WORKDIR/builtins64.s32o" ]] || { echo "failed to assemble builtins64" >&2; exit 1; }
fi

BUILTINS_FP64_SRC="$SCRIPT_DIR/builtins_fp64.s"
if [[ -f "$BUILTINS_FP64_SRC" ]]; then
    run_exe "$AS_EXE" "$WORKDIR/builtins_fp64.log" "$BUILTINS_FP64_SRC" "$WORKDIR/builtins_fp64.s32o"
    [[ -s "$WORKDIR/builtins_fp64.s32o" ]] || { echo "failed to assemble builtins_fp64" >&2; exit 1; }
fi

# Build libc with stage07 compiler (printf_varargs: the tools built from
# it below print their numbers with fprintf)
LIBC_OBJS=""
TOOL_INC="-I$SCRIPT_DIR/include"    # the tools are C against stage08's <stdio.h>
for name in string_extra string_more ctype convert stdio malloc posix_fs posix_time posix_math posix_proc printf_varargs; do
    run_exe "$STAGE7_CC" "$WORKDIR/${name}.cc.log" "$LIBC_DIR/${name}.c" "$WORKDIR/${name}.s"
    [[ -s "$WORKDIR/${name}.s" ]] || { echo "failed to compile ${name}.c" >&2; exit 1; }
    run_exe "$AS_EXE" "$WORKDIR/${name}.as.log" "$WORKDIR/${name}.s" "$WORKDIR/${name}.s32o"
    [[ -s "$WORKDIR/${name}.s32o" ]] || { echo "failed to assemble ${name}.s" >&2; exit 1; }
    LIBC_OBJS="$LIBC_OBJS $WORKDIR/${name}.s32o"
done

run_exe "$STAGE7_CC" "$WORKDIR/start.cc.log" "$LIBC_DIR/start.c" "$WORKDIR/start.s"
[[ -s "$WORKDIR/start.s" ]] || { echo "failed to compile start.c" >&2; exit 1; }
run_exe "$AS_EXE" "$WORKDIR/start.as.log" "$WORKDIR/start.s" "$WORKDIR/start.s32o"
[[ -s "$WORKDIR/start.s32o" ]] || { echo "failed to assemble start.s" >&2; exit 1; }

RUNTIME_CRT0="$WORKDIR/crt0.s32o"
RUNTIME_MMIO_NO_START_OBJ="$WORKDIR/mmio_no_start.s32o"
BUILTINS64_OBJ=""
if [[ -s "$WORKDIR/builtins64.s32o" ]]; then
    BUILTINS64_OBJ="$WORKDIR/builtins64.s32o"
fi
BUILTINS_FP64_OBJ=""
if [[ -s "$WORKDIR/builtins_fp64.s32o" ]]; then
    BUILTINS_FP64_OBJ="$WORKDIR/builtins_fp64.s32o"
fi
# The stage07 assembler caps BSS at 16MB and the compiler's tables pass that
# now (the SQLite-sized ceilings), so the compiler's own assembly goes through
# a stage08 assembler built here with stage07's compiler -- stage07 output,
# so stage07 tools may build it; the same step build-s12cc.sh takes.
BIG_AS="$WORKDIR/big-s32-as.s32x"
run_exe "$STAGE7_CC" "$WORKDIR/big-s32-as.cc.log" "$TOOL_INC" "$SCRIPT_DIR/tools/s32-as.c" "$WORKDIR/big-s32-as.s"
[[ -s "$WORKDIR/big-s32-as.s" ]] || { echo "failed to compile tools/s32-as.c for the big assembler" >&2; exit 1; }
run_exe "$AS_EXE" "$WORKDIR/big-s32-as.as.log" "$WORKDIR/big-s32-as.s" "$WORKDIR/big-s32-as.s32o"
[[ -s "$WORKDIR/big-s32-as.s32o" ]] || { echo "failed to assemble the big assembler" >&2; exit 1; }
run_exe "$LD_EXE" "$WORKDIR/big-s32-as.ld.log" -o "$BIG_AS" --mmio 64K \
    "$RUNTIME_CRT0" "$WORKDIR/big-s32-as.s32o" "$WORKDIR/start.s32o" "$RUNTIME_MMIO_NO_START_OBJ" \
    $BUILTINS64_OBJ $BUILTINS_FP64_OBJ $LIBC_OBJS
[[ -s "$BIG_AS" ]] || { echo "failed to link the big assembler" >&2; exit 1; }

# And the stage08 linker, the same way: a compiler binary (gen1, gen2,
# gen3) is linked with --heap-size max -- its per-function tables grow on
# the heap, and stage07's linker leaves a fixed 64MB gap.  build-s12cc.sh
# links cc.s32x so too.
BIG_LD="$WORKDIR/big-s32-ld.s32x"
run_exe "$STAGE7_CC" "$WORKDIR/big-s32-ld.cc.log" "$TOOL_INC" "$SCRIPT_DIR/tools/s32-ld.c" "$WORKDIR/big-s32-ld.s"
[[ -s "$WORKDIR/big-s32-ld.s" ]] || { echo "failed to compile tools/s32-ld.c for the big linker" >&2; exit 1; }
run_exe "$AS_EXE" "$WORKDIR/big-s32-ld.as.log" "$WORKDIR/big-s32-ld.s" "$WORKDIR/big-s32-ld.s32o"
[[ -s "$WORKDIR/big-s32-ld.s32o" ]] || { echo "failed to assemble the big linker" >&2; exit 1; }
run_exe "$LD_EXE" "$WORKDIR/big-s32-ld.ld.log" -o "$BIG_LD" --mmio 64K \
    "$RUNTIME_CRT0" "$WORKDIR/big-s32-ld.s32o" "$WORKDIR/start.s32o" "$RUNTIME_MMIO_NO_START_OBJ" \
    $BUILTINS64_OBJ $BUILTINS_FP64_OBJ $LIBC_OBJS
[[ -s "$BIG_LD" ]] || { echo "failed to link the big linker" >&2; exit 1; }

LIBC_START_OBJ="$WORKDIR/start.s32o"
STAGE7_LIBC_OBJS="$LIBC_OBJS"
STAGE7_LIBC_START_OBJ="$LIBC_START_OBJ"

echo "Compiler (stage07): $STAGE7_CC"
echo "Assembler: $AS_EXE"
echo "Linker: $LD_EXE"

PASS=0
FAIL=0
TOTAL=0
SHAPE_WARN=0
SHAPE_WARN_FILE="$WORKDIR/shape.warn"
: > "$SHAPE_WARN_FILE"

# ============================================================
# Step 2: Build gen1_cc using stage07's s12cc (building stage08 compiler)
# ============================================================
echo ""
echo "=== Step 2: Build gen1_cc (compiled by stage07 s12cc) ==="

STAGE_CC_SRC="$SCRIPT_DIR/s12cc.c"
[[ -s "$STAGE_CC_SRC" ]] || { echo "ERROR: s12cc.c not found" >&2; exit 1; }

TOTAL=$((TOTAL + 1))

# Compile stage08 source with stage07 compiler
run_exe "$STAGE7_CC" "$WORKDIR/gen1_cc-compile.log" "$STAGE_CC_SRC" "$WORKDIR/gen1_cc.s"
if [[ ! -s "$WORKDIR/gen1_cc.s" ]]; then
    printf "  %-30s FAIL (compile)\n" "gen1_cc-build:"
    tail -n 20 "$WORKDIR/gen1_cc-compile.log" >&2
    FAIL=$((FAIL + 1))
else
    run_exe "$BIG_AS" "$WORKDIR/gen1_cc-assemble.log" "$WORKDIR/gen1_cc.s" "$WORKDIR/gen1_cc.s32o"
    if [[ ! -s "$WORKDIR/gen1_cc.s32o" ]]; then
        printf "  %-30s FAIL (assemble)\n" "gen1_cc-build:"
        FAIL=$((FAIL + 1))
    else
        run_exe "$BIG_LD" "$WORKDIR/gen1_cc-link.log" \
            -o "$WORKDIR/gen1_cc.s32x" --mmio 64K --heap-size max --stack-size 16M --mem-size 1G \
            "$RUNTIME_CRT0" "$WORKDIR/gen1_cc.s32o" "$LIBC_START_OBJ" "$RUNTIME_MMIO_NO_START_OBJ" \
            $BUILTINS64_OBJ $BUILTINS_FP64_OBJ $LIBC_OBJS
        if [[ ! -s "$WORKDIR/gen1_cc.s32x" ]]; then
            printf "  %-30s FAIL (link)\n" "gen1_cc-build:"
            FAIL=$((FAIL + 1))
        else
            printf "  %-30s PASS\n" "gen1_cc-build:"
            PASS=$((PASS + 1))
        fi
    fi
fi

# ============================================================
# Step 2b: Recompile libc with gen1_cc (HIR/SSA ABI)
#
# Stage04's tree-walk codegen clobbers r11-r18 without saving them.
# Stage05's register allocator assumes r11-r28 are callee-saved.
# Programs compiled by gen1_cc must link against gen1_cc-compiled libc
# to get a consistent ABI.
# ============================================================
GEN1_CC_EXE="$WORKDIR/gen1_cc.s32x"
G1_LIBC_OBJS=""
G1_LIBC_START_OBJ=""

if [[ -s "$GEN1_CC_EXE" ]]; then
    echo ""
    echo "=== Step 2b: Recompile libc with gen1_cc (HIR/SSA ABI) ==="

    # printf comes from Gay dtoa + printf_enhanced + runtime convert
    # (same trio as build-s12cc.sh's gen1 lib; printf_varargs retired),
    # and %ls/%lc from wchar.c, whose encoding locale_state.c says
    # (locale_none.c standing in for the named locales)
    G1_RT_SRCS="dtoa printf_enhanced convert_rt wchar locale_state locale_none"
    for name in string_extra string_more ctype convert stdio malloc posix_fs posix_time posix_math posix_proc $G1_RT_SRCS; do
        case "$name" in
          dtoa)
            run_exe "$GEN1_CC_EXE" "$WORKDIR/g1_${name}.cc.log" \
                -DIEEE_8087 -DOmit_Private_Memory -DNo_Hex_NaN -DNO_ERRNO -DBad_float_h \
                "-I$SCRIPT_DIR/include" "$SELFHOST_DIR/../runtime/dtoa.c" "$WORKDIR/g1_${name}.s" ;;
          printf_enhanced)
            run_exe "$GEN1_CC_EXE" "$WORKDIR/g1_${name}.cc.log" \
                "-I$SCRIPT_DIR/include" "$SELFHOST_DIR/../runtime/printf_enhanced.c" "$WORKDIR/g1_${name}.s" ;;
          convert_rt)
            run_exe "$GEN1_CC_EXE" "$WORKDIR/g1_${name}.cc.log" \
                "-I$SCRIPT_DIR/include" "$SELFHOST_DIR/../runtime/convert.c" "$WORKDIR/g1_${name}.s" ;;
          wchar|locale_state|locale_none)
            run_exe "$GEN1_CC_EXE" "$WORKDIR/g1_${name}.cc.log" \
                "-I$SCRIPT_DIR/include" "$SELFHOST_DIR/../runtime/${name}.c" "$WORKDIR/g1_${name}.s" ;;
          *)
            run_exe "$GEN1_CC_EXE" "$WORKDIR/g1_${name}.cc.log" "$LIBC_DIR/${name}.c" "$WORKDIR/g1_${name}.s" ;;
        esac
        if [[ ! -s "$WORKDIR/g1_${name}.s" ]]; then
            echo "  WARN: gen1 failed to compile ${name}.c, falling back to stage07 libc" >&2
            G1_LIBC_OBJS=""
            break
        fi
        run_exe "$AS_EXE" "$WORKDIR/g1_${name}.as.log" "$WORKDIR/g1_${name}.s" "$WORKDIR/g1_${name}.s32o"
        if [[ ! -s "$WORKDIR/g1_${name}.s32o" ]]; then
            echo "  WARN: gen1 libc assemble failed: ${name}.s" >&2
            G1_LIBC_OBJS=""
            break
        fi
        G1_LIBC_OBJS="$G1_LIBC_OBJS $WORKDIR/g1_${name}.s32o"
    done

    # setjmp / longjmp: the clang runtime's assembly, as build-s12cc.sh
    # takes it (test_setjmp calls them)
    if [[ -n "$G1_LIBC_OBJS" ]]; then
        run_exe "$AS_EXE" "$WORKDIR/g1_setjmp.as.log" "$SELFHOST_DIR/../runtime/setjmp.s" "$WORKDIR/g1_setjmp.s32o"
        if [[ -s "$WORKDIR/g1_setjmp.s32o" ]]; then
            G1_LIBC_OBJS="$G1_LIBC_OBJS $WORKDIR/g1_setjmp.s32o"
        else
            echo "  WARN: setjmp.s did not assemble" >&2
        fi
    fi

    if [[ -n "$G1_LIBC_OBJS" ]]; then
        run_exe "$GEN1_CC_EXE" "$WORKDIR/g1_start.cc.log" -mlong-calls "$LIBC_DIR/start.c" "$WORKDIR/g1_start.s"   # see build-s12cc.sh
        if [[ -s "$WORKDIR/g1_start.s" ]]; then
            TOTAL=$((TOTAL + 1))
            if ! check_long_calls "$WORKDIR/g1_start.s" "g1_start"; then
                printf "  %-30s FAIL (long-call shape)\n" "g1_start:"
                FAIL=$((FAIL + 1))
            elif ! grep -qE '^[[:space:]]*lui r2, %hi\(main\)$' "$WORKDIR/g1_start.s"; then
                printf "  %-30s FAIL (no %%hi(main))\n" "g1_start:"
                FAIL=$((FAIL + 1))
            else
                printf "  %-30s PASS\n" "g1_start:"
                PASS=$((PASS + 1))
            fi
            run_exe "$AS_EXE" "$WORKDIR/g1_start.as.log" "$WORKDIR/g1_start.s" "$WORKDIR/g1_start.s32o"
            if [[ -s "$WORKDIR/g1_start.s32o" ]]; then
                G1_LIBC_START_OBJ="$WORKDIR/g1_start.s32o"
                echo "  gen1-compiled libc ready (HIR/SSA ABI, r11-r28 callee-saved)"
            fi
            # GitHub issue 65: getenv's object must not carry fabs.
            TOTAL=$((TOTAL + 1))
            if strings -a -n 4 "$WORKDIR/g1_posix_proc.s32o" | grep -qx fabs; then
                printf "  %-30s FAIL (fabs in posix_proc)\n" "posix-split:"
                FAIL=$((FAIL + 1))
            elif ! strings -a -n 4 "$WORKDIR/g1_posix_math.s32o" | grep -qx fabs; then
                printf "  %-30s FAIL (no fabs in posix_math)\n" "posix-split:"
                FAIL=$((FAIL + 1))
            else
                printf "  %-30s PASS\n" "posix-split:"
                PASS=$((PASS + 1))
            fi
        fi
    fi

fi

# If gen1 libc was built, use it for all subsequent test linking.
# Runtime asm objects (crt0, mmio_no_start) are ABI-neutral.
if [[ -n "$G1_LIBC_OBJS" && -n "$G1_LIBC_START_OBJ" ]]; then
    LIBC_OBJS="$G1_LIBC_OBJS"
    LIBC_START_OBJ="$G1_LIBC_START_OBJ"
fi

# ============================================================
# Step 3: Test gen1_cc by compiling and running test programs
# ============================================================

if [[ -s "$GEN1_CC_EXE" ]]; then
    echo ""
    echo "=== Step 3: gen1_cc compiler tests ==="

    for tst in "$TESTS_DIR"/test_spike.c "$TESTS_DIR"/test_phase2.c "$TESTS_DIR"/test_phase3.c "$TESTS_DIR"/test_phase4.c "$TESTS_DIR"/test_phase5.c "$TESTS_DIR"/test_phase6.c "$TESTS_DIR"/test_phase7.c "$TESTS_DIR"/test_phase8.c "$TESTS_DIR"/test_phase9.c "$TESTS_DIR"/test_phase10.c "$TESTS_DIR"/test_phase11.c "$TESTS_DIR"/test_phase12.c "$TESTS_DIR"/test_phase13.c "$TESTS_DIR"/test_phase14.c "$TESTS_DIR"/test_phase15.c "$TESTS_DIR"/test_phase16.c "$TESTS_DIR"/test_phase17.c "$TESTS_DIR"/test_phase18.c "$TESTS_DIR"/test_phase19.c "$TESTS_DIR"/test_phase20.c "$TESTS_DIR"/test_phase21.c "$TESTS_DIR"/test_phase22.c "$TESTS_DIR"/test_phase23.c "$TESTS_DIR"/test_phase24.c "$TESTS_DIR"/test_phase25.c "$TESTS_DIR"/test_phase26.c "$TESTS_DIR"/test_phase27.c "$TESTS_DIR"/test_phase28.c "$TESTS_DIR"/test_phase29.c "$TESTS_DIR"/test_phase30.c "$TESTS_DIR"/test_phase31.c "$TESTS_DIR"/test_phase32.c "$TESTS_DIR"/test_phase33.c "$TESTS_DIR"/test_short.c "$TESTS_DIR"/test_bitfields.c "$TESTS_DIR"/test_many_args.c "$TESTS_DIR"/test_pp_predefs.c "$TESTS_DIR"/test_ret_widen.c "$TESTS_DIR"/test_libutf_bugs.c "$TESTS_DIR"/test_decl_list.c "$TESTS_DIR"/test_sqlite_bugs.c "$TESTS_DIR"/test_narrow_rmw.c "$TESTS_DIR"/test_tentative_init.c "$TESTS_DIR"/test_grouped_ptr_array.c "$TESTS_DIR"/test_const_shift.c "$TESTS_DIR"/test_const_wide.c "$TESTS_DIR"/test_pp_if_text.c "$TESTS_DIR"/test_addr_paren.c "$TESTS_DIR"/test_int_to_ptr_paren.c "$TESTS_DIR"/test_define_big.c "$TESTS_DIR"/test_string_concat.c "$TESTS_DIR"/test_duff_jt.c "$TESTS_DIR"/test_jt_fallthrough.c "$TESTS_DIR"/test_jt_goto_case.c "$TESTS_DIR"/test_pp_dis_args.c "$TESTS_DIR"/test_fnptr_local.c "$TESTS_DIR"/test_fp64_split.c "$TESTS_DIR"/test_fnptr_double.c "$TESTS_DIR"/test_inline.c "$TESTS_DIR"/test_dce_inline.c "$TESTS_DIR"/test_leaf_frame.c "$TESTS_DIR"/test_retpin.c "$TESTS_DIR"/test_bigframe_r30.c "$TESTS_DIR"/test_dual_base.c "$TESTS_DIR"/test_static_decls.c "$TESTS_DIR"/test_rowptr_ptr.c "$TESTS_DIR"/test_many_funcs.c "$TESTS_DIR"/test_big_expansion.c "$TESTS_DIR"/test_big_function.c "$TESTS_DIR"/test_front_tables.c "$TESTS_DIR"/test_fnptr_void_sig.c "$TESTS_DIR"/test_nesting.c "$TESTS_DIR"/test_dce_refs.c "$TESTS_DIR"/test_many_ctemps.c "$TESTS_DIR"/test_include_deep.c "$TESTS_DIR"/test_src_moves.c "$TESTS_DIR"/test_many_structs.c "$TESTS_DIR"/test_fnptr_parens.c "$TESTS_DIR"/test_spill_slots.c "$TESTS_DIR"/test_block_slots.c "$TESTS_DIR"/test_inline_loop.c "$TESTS_DIR"/test_2d_init.c "$TESTS_DIR"/test_pp_param_in_string.c "$TESTS_DIR"/test_static_list.c "$TESTS_DIR"/test_row_param.c "$TESTS_DIR"/test_pp_octal.c "$TESTS_DIR"/test_big_agg.c "$TESTS_DIR"/test_clit_init.c "$TESTS_DIR"/test_nan_inf.c "$TESTS_DIR"/test_fp_convert.c "$TESTS_DIR"/test_typedef_array.c "$TESTS_DIR"/test_setjmp.c "$TESTS_DIR"/test_tail_escape.c "$TESTS_DIR"/test_udiv32.c "$TESTS_DIR"/test_typedef_shadow.c "$TESTS_DIR"/test_member_addr_call.c "$TESTS_DIR"/test_hex_escape.c "$TESTS_DIR"/test_sizeof_string.c "$TESTS_DIR"/test_frameless_args.c "$TESTS_DIR"/test_phi_undef.c "$TESTS_DIR"/test_float_promote.c "$TESTS_DIR"/test_ll_shift_var.c "$TESTS_DIR"/test_cse_literal.c "$TESTS_DIR"/test_sr_stride.c "$TESTS_DIR"/test_mem_blocks.c "$TESTS_DIR"/test_retpin_phis.c "$TESTS_DIR"/test_loop_rotate.c "$TESTS_DIR"/test_known_bits.c "$TESTS_DIR"/test_unroll.c "$TESTS_DIR"/test_const_select.c "$TESTS_DIR"/test_gbase.c "$TESTS_DIR"/test_dead_slots.c "$TESTS_DIR"/test_sroa.c "$TESTS_DIR"/test_phi_bias.c "$TESTS_DIR"/test_respill.c "$TESTS_DIR"/test_has_include.c "$TESTS_DIR"/test_decl_stars.c "$TESTS_DIR"/test_ptr_alias.c "$TESTS_DIR"/test_mem_join.c "$TESTS_DIR"/test_volatile.c "$TESTS_DIR"/test_loop_load.c "$TESTS_DIR"/test_dead_store.c "$TESTS_DIR"/test_usual_conv.c "$TESTS_DIR"/test_jt_block_case.c "$TESTS_DIR"/test_memcpy_inline.c "$TESTS_DIR"/test_pair_many.c "$TESTS_DIR"/test_phi_web.c "$TESTS_DIR"/test_blk_reload.c "$TESTS_DIR"/test_join_split.c "$TESTS_DIR"/test_peel.c "$TESTS_DIR"/test_retpin_chain.c "$TESTS_DIR"/test_retpin_saddr.c "$TESTS_DIR"/test_fuzz_found.c "$TESTS_DIR"/test_fuzz_reload.c "$TESTS_DIR"/test_fuzz_pin.c "$TESTS_DIR"/test_fuzz_licmconst.c "$TESTS_DIR"/test_opt_review.c "$TESTS_DIR"/test_rodata.c "$TESTS_DIR"/test_unprototyped.c "$TESTS_DIR"/test_stmt_expr_conv.c "$TESTS_DIR"/test_fnptr_array_redecl.c "$TESTS_DIR"/test_ndim_arrays.c "$TESTS_DIR"/test_struct_cond.c "$TESTS_DIR"/test_varargs_struct.c "$TESTS_DIR"/test_offsetof_designators.c "$TESTS_DIR"/test_call_designator.c "$TESTS_DIR"/test_dim_type_state.c "$TESTS_DIR"/test_dim_leading_num.c "$TESTS_DIR"/test_typedef_array_ptr.c "$TESTS_DIR"/test_paren_declarators.c "$TESTS_DIR"/test_complex.c "$TESTS_DIR"/test_fp_literals.c "$TESTS_DIR"/test_long_string.c "$TESTS_DIR"/test_hoist_budget.c "$TESTS_DIR"/test_stmt_temps.c "$TESTS_DIR"/test_wide_init.c "$TESTS_DIR"/test_cmdline_defs.c "$TESTS_DIR"/test_lexical.c "$TESTS_DIR"/test_preprocessor.c "$TESTS_DIR"/test_types.c "$TESTS_DIR"/test_expressions.c "$TESTS_DIR"/test_declarations.c "$TESTS_DIR"/test_statements.c "$TESTS_DIR"/test_functions.c "$TESTS_DIR"/test_library.c "$TESTS_DIR"/test_literal_elems.c "$TESTS_DIR"/test_wide_concat.c \
         "$TESTS_DIR"/test_aligned_types.c "$TESTS_DIR"/test_long_lists.c "$TESTS_DIR"/test_pragma_pack.c; do
        [[ -f "$tst" ]] || continue
        tname="$(basename "$tst" .c)"
        TOTAL=$((TOTAL + 1))

        # Compile with gen1_cc (pass -I for tests that need system headers)
        EXTRA_CC_ARGS=""
        if [[ "$tname" == "test_phase26" || "$tname" == "test_float_promote" || "$tname" == "test_has_include" || "$tname" == "test_wide_init" || "$tname" == "test_library" || "$tname" == "test_pragma_pack" ]]; then
            EXTRA_CC_ARGS="-I $SCRIPT_DIR/include"
        fi
        if [[ "$tname" == "test_cmdline_defs" ]]; then
            EXTRA_CC_ARGS="-DONE -DOCT=010 -DBIG=3000000000LL -DNEG=-5 -D SPACED=7 -DEMPTY="
            for xi in $(seq 0 39); do EXTRA_CC_ARGS="$EXTRA_CC_ARGS -DX$xi=$xi"; done
        fi
        if [[ "$tname" == "test_sqlite_bugs" ]]; then
            EXTRA_CC_ARGS="-mlong-calls"    # every direct call address-forming
        fi
        # GitHub issue 73: inliner+DCE.  Default is tiny bodies only (budget 12, no moves).
        if [[ "$tname" == "test_inline_loop" ]]; then
            # GitHub issue 73: loop/switch-bearing statics need budget 200 to splice.
            S12CC_INLINE=200 run_exe "$GEN1_CC_EXE" "$WORKDIR/${tname}-gen1_cc.log" $EXTRA_CC_ARGS "$tst" "$WORKDIR/${tname}.s"
        elif [[ "$tname" == "test_dce_inline" || "$tname" == "test_inline" ]]; then
            S12CC_INLINE=20 run_exe "$GEN1_CC_EXE" "$WORKDIR/${tname}-gen1_cc.log" $EXTRA_CC_ARGS "$tst" "$WORKDIR/${tname}.s"
        elif [[ "$tname" == "test_src_moves" ]]; then
            # lex_src moved at every growth, the old block filled with garbage
            S12CC_SRCMOVE=1 run_exe "$GEN1_CC_EXE" "$WORKDIR/${tname}-gen1_cc.log" $EXTRA_CC_ARGS "$tst" "$WORKDIR/${tname}.s"
        elif [[ "$tname" == "test_phi_web" || "$tname" == "test_respill" || "$tname" == "test_blk_reload" || "$tname" == "test_hoist_budget" ]]; then
            HIR_RA_DEBUG=1 run_exe "$GEN1_CC_EXE" "$WORKDIR/${tname}-gen1_cc.log" $EXTRA_CC_ARGS "$tst" "$WORKDIR/${tname}.s"
        else
            run_exe "$GEN1_CC_EXE" "$WORKDIR/${tname}-gen1_cc.log" $EXTRA_CC_ARGS "$tst" "$WORKDIR/${tname}.s"
        fi
        if [[ ! -s "$WORKDIR/${tname}.s" ]]; then
            printf "  %-30s FAIL (compile)\n" "$tname:"
            tail -n 20 "$WORKDIR/${tname}-gen1_cc.log" >&2
            FAIL=$((FAIL + 1))
            continue
        fi
        if ! check_noop_addi_self "$WORKDIR/${tname}.s" "$tname"; then
            printf "  %-30s FAIL (asm shape)\n" "$tname:"
            FAIL=$((FAIL + 1))
            continue
        fi
        if ! check_missed_immediate_ops "$WORKDIR/${tname}.s" "$tname"; then
            printf "  %-30s FAIL (imm shape)\n" "$tname:"
            FAIL=$((FAIL + 1))
            continue
        fi
        if [[ "$tname" == "test_sqlite_bugs" ]]; then
            if ! check_long_calls "$WORKDIR/${tname}.s" "$tname"; then
                printf "  %-30s FAIL (long-call shape)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # GitHub issue 64: top-level fall-through still emits a jump table;
        # Duff's device (nested labels) must not.
        if [[ "$tname" == "test_jt_fallthrough" ]]; then
            if ! grep -qE '\.LJT' "$WORKDIR/${tname}.s"; then
                printf "  %-30s FAIL (no jump table)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        if [[ "$tname" == "test_duff_jt" ]]; then
            if grep -qE '\.LJT' "$WORKDIR/${tname}.s"; then
                printf "  %-30s FAIL (duff got a jump table)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        if [[ "$tname" == "test_phi_web" ]]; then
            # the spilled header phi and its join phi share a slot (memory model step 5)
            if ! grep -q '^PHIWEB' "$WORKDIR/${tname}-gen1_cc.log"; then
                printf "  %-30s FAIL (no phi web formed)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        if [[ "$tname" == "test_blk_reload" ]]; then
            # a spilled value read repeatedly in one block is reloaded once
            # for that block (memory model step 5b.2) and the reload kept
            if ! grep -q '^RELOAD v=' "$WORKDIR/${tname}-gen1_cc.log"; then
                printf "  %-30s FAIL (no block reload made)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        if [[ "$tname" == "test_rodata" ]]; then
            # The jump table is emitted under .rodata, ahead of .data
            # (selfhost ISSUES-99); the program checks the rest itself.
            if ! awk '/^\.rodata/{r=1} /^\.data/{r=0} /^\.LJT/{if(r)ok=1} END{exit !ok}' "$WORKDIR/${tname}.s"; then
                printf "  %-30s FAIL (jump table not in .rodata)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        if [[ "$tname" == "test_pair_many" ]]; then
            # the i64 local with twelve hi-half stores is promoted: no frame slot in many()
            if awk '/^many:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -qE '(ldw|stw) r[0-9]+, r29,|stw r29, r[0-9]+,'; then
                printf "  %-30s FAIL (many() keeps its i64 in the frame)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        if [[ "$tname" == "test_memcpy_inline" ]]; then
            # constant-size copies up to 64 bytes are inline; only big() calls
            if [[ "$(grep -cE 'jal r31, memcpy$' "$WORKDIR/${tname}.s")" != "1" ]]; then
                printf "  %-30s FAIL (expected exactly one memcpy call)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        if [[ "$tname" == "test_jt_block_case" ]]; then
            # a case label inside a plain block keeps the table (selfhost
            # ISSUES-96); the label under the if in guarded() still declines
            if [[ "$(grep -cE '^\.LJT' "$WORKDIR/${tname}.s")" != "1" ]]; then
                printf "  %-30s FAIL (expected exactly one jump table)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # GitHub issue 73: inlined static add1/dec dropped; address-taken
        # id and the too-many-sites many stay.
        if [[ "$tname" == "test_dce_inline" ]]; then
            if grep -qE '^add1:' "$WORKDIR/${tname}.s"; then
                printf "  %-30s FAIL (add1 not DCE'd)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
            if grep -qE '^dec:' "$WORKDIR/${tname}.s"; then
                printf "  %-30s FAIL (dec not DCE'd)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
            if ! grep -qE '^id:' "$WORKDIR/${tname}.s"; then
                printf "  %-30s FAIL (id dropped)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
            if ! grep -qE '^many:' "$WORKDIR/${tname}.s"; then
                printf "  %-30s FAIL (many dropped)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # Past the old 16,384 references DCE kept everything: dead_one
        # goes, and the chain of statics reached through statics stays.
        if [[ "$tname" == "test_dce_refs" ]]; then
            if grep -qE '^dead_one:' "$WORKDIR/${tname}.s" || ! grep -qE '^w99:' "$WORKDIR/${tname}.s"; then
                printf "  %-30s FAIL (dead_one kept or w99 dropped)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # GitHub issue 73: frameless leaf add1 has no r31/r30 save;
        # sumarr's array keeps an SP-relative frame (no FP setup);
        # withcall saves lr but not the frame pointer.  r30 may appear
        # as a GPR on the omit-fp path.
        # The strength-reduced stride is folded: no slli left in sumw.
        if [[ "$tname" == "test_sr_stride" ]]; then
            if awk '/^sumw:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -q 'slli'; then
                printf "  %-30s FAIL (sumw builds its stride at run time)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # Two counted loops, fully unrolled: no branch left in tally8.
        if [[ "$tname" == "test_unroll" ]]; then
            if awk '/^tally8:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -qE '^[[:space:]]+(b[a-z]+|jal r0)[[:space:]]'; then
                printf "  %-30s FAIL (tally8 still loops)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # The last round is peeled: rounds' loop keeps its own test and
        # no other conditional branch.
        if [[ "$tname" == "test_peel" ]]; then
            if [[ "$(awk '/^rounds:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -cE '^[[:space:]]+b[a-z]+[[:space:]]')" != 1 ]]; then
                printf "  %-30s FAIL (rounds still tests r inside the loop)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # xtime's (x & 0x80) ? 0x1b : 0 is a mask, not a branch, and the
        # mask is two shifts, not a compare and a negate.
        if [[ "$tname" == "test_const_select" ]]; then
            if awk '/^dbl:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -qE '^[[:space:]]+b[a-z]+[[:space:]]'; then
                printf "  %-30s FAIL (dbl branches)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
            if awk '/^dbl:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -qE '^[[:space:]]+sne[[:space:]]'; then
                printf "  %-30s FAIL (dbl builds its mask with sne)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # The table's address is built once, outside mix's loop.
        if [[ "$tname" == "test_gbase" ]]; then
            if [[ "$(awk '/^mix:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -c '%hi(squares)')" != 1 ]]; then
                printf "  %-30s FAIL (mix rebuilds the address of squares)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # scratch's array and long long are never read: no stores.
        if [[ "$tname" == "test_dead_slots" ]]; then
            if awk '/^scratch:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -qE '^[[:space:]]+st[bhw][[:space:]]'; then
                printf "  %-30s FAIL (scratch stores to a slot nothing reads)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # spin's two byte arrays live in registers: no byte goes through its frame.
        if [[ "$tname" == "test_sroa" ]]; then
            if awk '/^spin:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -qE '^[[:space:]]+(ldbu?|stb) r[0-9]+, r(29|30),'; then
                printf "  %-30s FAIL (spin keeps an array in its frame)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # mixer's invariants mostly stay in the loop, and the allocator
        # converges (67 rounds and 14 s here when LICM hoisted them all).
        if [[ "$tname" == "test_hoist_budget" ]]; then
            rounds=$(grep -c 'RA nodes' "$WORKDIR/${tname}-gen1_cc.log")
            if [[ "$rounds" -gt 40 ]]; then
                printf "  %-30s FAIL (%s allocator rounds)\n" "$tname:" "$rounds"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # round16 spills long-lived words, not temporaries: few slots are
        # stored only to be reloaded on the next line (3 now; 25 when the
        # respill victim was the failed temporary).
        if [[ "$tname" == "test_respill" ]]; then
            pp=$(awk '/^round16:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | awk '/^[[:space:]]+stw r29,/{split($0,a,","); s=a[3]; next} /^[[:space:]]+ldw r[0-9]+, r29,/{split($0,b,","); if (s!="" && b[3]==s) n++} {s=""} END{print n+0}')
            if [[ "$pp" -gt 8 ]]; then
                printf "  %-30s FAIL (round16 spills temporaries: %s store-reload pairs)\n" "$tname:" "$pp"
                FAIL=$((FAIL + 1))
                continue
            fi
            # Memory model step 5b.1: round16's in[k] addresses (ADDI of the
            # register-resident `in`) are respill victims recomputed at their
            # uses, not stored to the frame -- 15 `addi r1, r3, N; stw r29, r1`
            # pairs before, none now -- and the allocator says so.
            if ! grep -q '^RESPILL.* remat$' "$WORKDIR/${tname}-gen1_cc.log"; then
                printf "  %-30s FAIL (no address ADDI rematerialized)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
            ast=$(awk '/^round16:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | awk '/^[[:space:]]+addi r1, r3, /{a=1;next} /^[[:space:]]+stw r29, r1,/{if(a)n++} {a=0} END{print n+0}')
            if [[ "$ast" -gt 0 ]]; then
                printf "  %-30s FAIL (round16 stores %s in[k] addresses to its frame)\n" "$tname:" "$ast"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # volatile: each function's loads and stores are what the source says.
        if [[ "$tname" == "test_volatile" ]]; then
            vcount() { awk -v f="$1:" '$1==f{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -cE "^[[:space:]]+$2[[:space:]]"; }
            vbad=""
            [[ "$(vcount read_twice 'ldw')" == 2 ]] || vbad="$vbad read_twice"
            [[ "$(vcount write_twice 'stw')" == 2 ]] || vbad="$vbad write_twice"
            [[ "$(vcount local_box 'stw')" -ge 2 && "$(vcount local_box 'ldw')" -ge 1 ]] || vbad="$vbad local_box"
            [[ "$(vcount poll_once 'ldw')" -ge 1 ]] || vbad="$vbad poll_once"
            [[ "$(vcount member_reads 'ldw')" == 3 ]] || vbad="$vbad member_reads"
            [[ "$(vcount cast_reads 'ldbu')" == 2 ]] || vbad="$vbad cast_reads"
            [[ "$(vcount plain_twice 'ldw')" == 1 ]] || vbad="$vbad plain_twice"
            if [[ -n "$vbad" ]]; then
                printf "  %-30s FAIL (volatile not honoured in:%s)\n" "$tname:" "$vbad"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # Dead stores across blocks: counts of frame stores (stw r29, ...) per
        # function; never_read's array goes entirely (the two stores left in
        # it are the inlined stir()'s, to a global).
        if [[ "$tname" == "test_dead_store" ]]; then
            stws() { awk -v f="$1:" '$1==f{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -cE '^[[:space:]]+st[bhw] r29,'; }
            dbad=""
            [[ "$(stws both_arms)" == 3 ]] || dbad="$dbad both_arms=$(stws both_arms)"
            [[ "$(stws one_arm_reads)" == 4 ]] || dbad="$dbad one_arm_reads=$(stws one_arm_reads)"
            [[ "$(stws never_read)" == 0 ]] || dbad="$dbad never_read=$(stws never_read)"
            [[ "$(awk '$1=="escaped:"{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -cE '^[[:space:]]+st[bhw][[:space:]]')" -ge 2 ]] || dbad="$dbad escaped"
            [[ "$(stws in_loop)" -ge 1 ]] || dbad="$dbad in_loop=$(stws in_loop)"
            [[ "$(grep -cE '^[[:space:]]+st[bhw] r29, r[0-9]+, -' "$WORKDIR/${tname}.s")" == 0 ]] || dbad="$dbad store-below-sp"
            if [[ -n "$dbad" ]]; then
                printf "  %-30s FAIL (dead stores:%s)\n" "$tname:" "$dbad"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # Two namings of one global in a statement are one load.
        if [[ "$tname" == "test_mem_join" ]]; then
            if [[ "$(awk '$1=="global_twice:"{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -cE '^[[:space:]]+ldw[[:space:]]')" != 1 ]]; then
                printf "  %-30s FAIL (global_twice loads knob twice)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # Loads out of loops: a hoisted load sits before the loop's first
        # label; one that stays is after it.
        if [[ "$tname" == "test_loop_load" ]]; then
            # the loop is the text from a backward branch's target label to the branch
            inloop() { awk -v f="$1:" '$1==f{p=1;n=0;next} p&&/^[A-Za-z_]/{exit} p{n++; line[n]=$0; if ($0 ~ /^\.L[0-9]+:$/) lab[substr($0,1,length($0)-1)]=n; if (match($0, /\.L[0-9]+$/)) { t=substr($0,RSTART); if (t in lab) { for (i=lab[t]; i<=n; i++) if (line[i] ~ /^[[:space:]]+ldw[[:space:]]/) c++ } } } END{print c+0}' "$WORKDIR/${tname}.s"; }
            lbad=""
            [[ "$(inloop rep)" == 0 ]] || lbad="$lbad rep"
            [[ "$(inloop rep_global)" == 0 ]] || lbad="$lbad rep_global"
            [[ "$(inloop rep_global_if)" -ge 1 ]] || lbad="$lbad rep_global_if(hoisted!)"
            [[ "$(inloop rep_other_word)" == 0 ]] || lbad="$lbad rep_other_word"
            [[ "$(inloop rep_store)" -ge 1 ]] || lbad="$lbad rep_store(hoisted!)"
            [[ "$(inloop rep_call)" -ge 1 ]] || lbad="$lbad rep_call(hoisted!)"
            [[ "$(inloop rep_ptr_if)" -ge 1 ]] || lbad="$lbad rep_ptr_if(hoisted!)"
            [[ "$(inloop rep_volatile)" -ge 1 ]] || lbad="$lbad rep_volatile(hoisted!)"
            if [[ -n "$lbad" ]]; then
                printf "  %-30s FAIL (loop loads:%s)\n" "$tname:" "$lbad"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # A byte xor a byte needs no mask.
        if [[ "$tname" == "test_known_bits" ]]; then
            if awk '/^mixb:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -q 'andi .*, 255'; then
                printf "  %-30s FAIL (mixb masks a byte xor)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # v[k-5] three times: one address, one load (equal literals CSE).
        if [[ "$tname" == "test_cse_literal" ]]; then
            if [[ "$(awk '/^pick3:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -c 'ldw')" != 1 ]]; then
                printf "  %-30s FAIL (pick3 loads v[k-5] more than once)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        if [[ "$tname" == "test_leaf_frame" ]]; then
            if awk '/^add1:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -qE 'stw r29, r31'; then
                printf "  %-30s FAIL (add1 kept a frame)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
            if ! awk '/^sumarr:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -qE 'addi r29, r29,'; then
                printf "  %-30s FAIL (sumarr lost its frame)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
            if awk '/^sumarr:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -qE 'addi r30, r29'; then
                printf "  %-30s FAIL (sumarr still sets up r30 as fp)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
            if ! awk '/^withcall:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -qE 'stw r29, r31'; then
                printf "  %-30s FAIL (withcall dropped lr save)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
            if awk '/^withcall:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -qE 'addi r30, r29'; then
                printf "  %-30s FAIL (withcall still sets up r30 as fp)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
            if awk '/^withcall:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -qE 'jal r0,'; then
                printf "  %-30s FAIL (withcall jal to next label)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # GitHub issue 72: afterloop accumulator lives in r1 — no copy at the ret.
        # diamond's join phi is r1 (each arm writes r1, no copy at the join).
        # GitHub issue 77: four non-overlapping phases of 30 call-crossing
        # values spill 56 values into ~15 shared slots.  Private slots put
        # the frame at 448 bytes; shared, 284.
        # GitHub issue 73: the loop/switch statics must actually have been
        # spliced, or the test proves nothing.
        if [[ "$tname" == "test_inline_loop" ]]; then
            if grep -qE '^(another|deeper|classify):' "$WORKDIR/${tname}.s"; then
                printf "  %-30s FAIL (static not spliced at budget 200)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # GitHub issue 77: sibling 80-int arrays share one 320-byte slot.
        # Without reuse the frame is ~640; with it, one array plus scalars.
        if [[ "$tname" == "test_block_slots" ]]; then
            fsz=$(awk '/^sibling:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -m1 -oE 'addi r29, r29, -[0-9]+' | grep -oE '[0-9]+$' || true)   # no frame: FAIL below, not a set -e exit
            if [[ -z "$fsz" || "$fsz" -gt 400 ]]; then
                printf "  %-30s FAIL (sibling frame is ${fsz:-?} bytes; block slots not reused)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # selfhost ISSUES-119: sixteen 256-byte structure returns, one per
        # statement, share a slot.  Without reuse the frame is over 4 KB.
        if [[ "$tname" == "test_stmt_temps" ]]; then
            fsz=$(awk '/^many:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -m1 -oE 'addi r29, r29, -[0-9]+' | grep -oE '[0-9]+$' || true)   # no frame: FAIL below, not a set -e exit
            if [[ -z "$fsz" || "$fsz" -gt 1024 ]]; then
                printf "  %-30s FAIL (many frame is ${fsz:-?} bytes; statement temporaries not reused)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        if [[ "$tname" == "test_spill_slots" ]]; then
            fsz=$(awk '/^phases:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -m1 -oE 'addi r29, r29, -[0-9]+' | grep -oE '[0-9]+$' || true)   # no frame: FAIL below, not a set -e exit
            if [[ -z "$fsz" || "$fsz" -gt 320 ]]; then
                printf "  %-30s FAIL (phases frame is ${fsz:-?} bytes; spill slots not shared)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        # GitHub issue 73: a >2047-byte frame that took the r30 color pops
        # through r3, not r1 (the return value).
        if [[ "$tname" == "test_bigframe_r30" ]]; then
            # the pop goes through r3, never r1 (the return value), and
            # the saves are read from the frame's top before sp moves
            bf="$(awk '/^bigframe:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s")"
            if ! grep -qE 'add r3, r29, r3' <<< "$bf" || ! grep -qE 'addi r29, r3, 0' <<< "$bf" ||
               grep -qE 'ldw r3[01], r29, -[48]$' <<< "$bf"; then
                printf "  %-30s FAIL (bigframe does not pop through r3)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi
        if [[ "$tname" == "test_retpin" ]]; then
            if awk '/^afterloop:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -qE 'addi r1, r[3-9], 0|addi r1, r1[0-9], 0|addi r1, r2[0-8], 0'; then
                printf "  %-30s FAIL (afterloop still copies to r1)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
            if ! awk '/^afterloop:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -qE 'add r1, r1,'; then
                printf "  %-30s FAIL (afterloop accumulator not in r1)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
            if awk '/^diamond:/{p=1;next} p&&/^[A-Za-z_]/{exit} p' "$WORKDIR/${tname}.s" | grep -qE 'addi r1, r[3-9], 0|addi r1, r1[0-9], 0|addi r1, r2[0-8], 0'; then
                printf "  %-30s FAIL (diamond still copies to r1)\n" "$tname:"
                FAIL=$((FAIL + 1))
                continue
            fi
        fi

        # Assemble
        run_exe "$AS_EXE" "$WORKDIR/${tname}-as.log" "$WORKDIR/${tname}.s" "$WORKDIR/${tname}.s32o"
        if [[ ! -s "$WORKDIR/${tname}.s32o" ]]; then
            printf "  %-30s FAIL (assemble)\n" "$tname:"
            tail -n 20 "$WORKDIR/${tname}-as.log" >&2
            FAIL=$((FAIL + 1))
            continue
        fi

        # Link
        run_exe "$LD_EXE" "$WORKDIR/${tname}-ld.log" \
            -o "$WORKDIR/${tname}.s32x" --mmio 64K \
            "$RUNTIME_CRT0" "$WORKDIR/${tname}.s32o" "$LIBC_START_OBJ" "$RUNTIME_MMIO_NO_START_OBJ" \
            $BUILTINS64_OBJ $BUILTINS_FP64_OBJ $LIBC_OBJS
        if [[ ! -s "$WORKDIR/${tname}.s32x" ]]; then
            printf "  %-30s FAIL (link)\n" "$tname:"
            tail -n 20 "$WORKDIR/${tname}-ld.log" >&2
            FAIL=$((FAIL + 1))
            continue
        fi

        # Run
        set +e
        run_exe_rc "$WORKDIR/${tname}.s32x" "$WORKDIR/${tname}-run.log"
        RUN_RC=$?
        set -e
        if [[ "$RUN_RC" -eq 0 ]]; then
            printf "  %-30s PASS\n" "$tname:"
            PASS=$((PASS + 1))
        else
            printf "  %-30s FAIL (rc=%d)\n" "$tname:" "$RUN_RC"
            cat "$WORKDIR/${tname}-run.log" >&2
            FAIL=$((FAIL + 1))
        fi
    done

    # Allocator variants, opt-in knobs the plain run never sets.  Each
    # test is compiled with the knob on and HIR_RA_DEBUG=1, must still be
    # right, and the named shape must show in the debug log.
    #  - test_phi_web, HIR_REGION=1 (memory model step 5b.3): at least one
    #    region; its loop-entry copies are where a rematerialized ADDI
    #    source read its base's register after another copy had
    #    overwritten it (the parallel-copy hazard, hcg_remat_reg_src).
    #  - test_join_split, HIR_REGION=1 (step 5b.4): a region whose value
    #    is live out of it, so a join phi was placed (joins=1 or more).
    #  - test_phi_web, HIR_PGO: the allocator on a measured profile
    #    (step 5b.6; tests/test_phi_web.pgo was made by the pipeline in
    #    pgo-profile.sh's header) -- loaded, and used for run().
    #  - test_phi_web, HIR_LINEAR_LIVE=1: the interval model.  It carried
    #    the fused-compare interval bug (ra_compute_ends saw nothing of a
    #    compare NOPed by an earlier ra_extend_fused_cmp once intervals
    #    were recomputed after the block reloads) as a wrong answer here.
    for rt in "region:test_phi_web:^REGION:HIR_REGION=1" \
              "region:test_join_split:^REGION.* joins=[1-9]:HIR_REGION=1" \
              "linear:test_phi_web:^RA fn=:HIR_LINEAR_LIVE=1" \
              "freq:test_phi_web:^RA fn=:HIR_RA_FREQ=3" \
              "pgo:test_phi_web:^PGO fn=run:HIR_PGO=$TESTS_DIR/test_phi_web.pgo"; do
        rtag="${rt%%:*}"; rt="${rt#*:}"
        rname="${rt%%:*}"; rt="${rt#*:}"
        rpat="${rt%%:*}"; renv="${rt#*:}"
        rbase="${rname}_${rtag}"
        TOTAL=$((TOTAL + 1))
        set +e
        export "$renv"
        HIR_RA_DEBUG=1 run_exe_rc "$GEN1_CC_EXE" "$WORKDIR/${rbase}-cc.log" \
            "$TESTS_DIR/${rname}.c" "$WORKDIR/${rbase}.s"
        PR_RC=$?
        unset "${renv%%=*}"
        set -e
        PR_OK=0
        if [[ "$PR_RC" -eq 0 && -s "$WORKDIR/${rbase}.s" ]] && grep -q "$rpat" "$WORKDIR/${rbase}-cc.log"; then
            run_exe "$AS_EXE" "$WORKDIR/${rbase}-as.log" "$WORKDIR/${rbase}.s" "$WORKDIR/${rbase}.s32o"
            run_exe "$LD_EXE" "$WORKDIR/${rbase}-ld.log" \
                -o "$WORKDIR/${rbase}.s32x" --mmio 64K \
                "$RUNTIME_CRT0" "$WORKDIR/${rbase}.s32o" "$LIBC_START_OBJ" "$RUNTIME_MMIO_NO_START_OBJ" \
                $BUILTINS64_OBJ $BUILTINS_FP64_OBJ $LIBC_OBJS
            if [[ -s "$WORKDIR/${rbase}.s32x" ]]; then
                set +e
                run_exe_rc "$WORKDIR/${rbase}.s32x" "$WORKDIR/${rbase}-run.log"
                PR_RC=$?
                set -e
                [[ "$PR_RC" -eq 0 ]] && PR_OK=1
            fi
        fi
        if [[ "$PR_OK" -eq 1 ]]; then
            printf "  %-30s PASS\n" "$rname ($renv):"
            PASS=$((PASS + 1))
        else
            printf "  %-30s FAIL (rc=%d, or the shape did not form)\n" "$rname ($renv):" "$PR_RC"
            FAIL=$((FAIL + 1))
        fi
    done

    # GitHub issue 55: getenv reaches the host environment.  Needs a
    # variable actually set, so it cannot ride the plain test loop.
    TOTAL=$((TOTAL + 1))
    set +e
    run_exe_rc "$GEN1_CC_EXE" "$WORKDIR/test_getenv-cc.log" \
        "$TESTS_DIR/test_getenv.c" "$WORKDIR/test_getenv.s"
    GE_RC=$?
    if [[ "$GE_RC" -eq 0 ]]; then
        GE_EXE=$(compile_and_link "test_getenv" "$TESTS_DIR/test_getenv.c" \
                     "$GEN1_CC_EXE" "$AS_EXE" "$LD_EXE")
        GE_RC=$?
        if [[ "$GE_RC" -eq 0 ]]; then
            S32_SELFTEST_ENV=ok run_exe_rc "$GE_EXE" "$WORKDIR/test_getenv.run.log"
            GE_RC=$?
        fi
    fi
    set -e
    if [[ "$GE_RC" -eq 0 ]]; then
        printf "  %-30s PASS\n" "test_getenv:"
        PASS=$((PASS + 1))
    else
        printf "  %-30s FAIL (rc=%d)\n" "test_getenv:" "$GE_RC"
        tail -n 20 "$WORKDIR/test_getenv.run.log" >&2 || true
        FAIL=$((FAIL + 1))
    fi

    # libc/stdio.c: the fd-named functions over the buffered streams, and
    # exit sending what the streams still hold.  Both write files, so they
    # run in the work directory; the second is run four ways.
    TOTAL=$((TOTAL + 1))
    set +e
    SF_EXE=$(compile_and_link "test_stdio_fd" "$TESTS_DIR/test_stdio_fd.c" \
                 "$GEN1_CC_EXE" "$AS_EXE" "$LD_EXE")
    SF_RC=$?
    if [[ "$SF_RC" -eq 0 ]]; then
        (cd "$WORKDIR" && run_exe_rc "$SF_EXE" "$WORKDIR/test_stdio_fd.run.log")
        SF_RC=$?
    fi
    set -e
    if [[ "$SF_RC" -eq 0 ]]; then
        printf "  %-30s PASS\n" "test_stdio_fd:"
        PASS=$((PASS + 1))
    else
        printf "  %-30s FAIL (check %d)\n" "test_stdio_fd:" "$SF_RC"
        FAIL=$((FAIL + 1))
    fi

    TOTAL=$((TOTAL + 1))
    set +e
    SX_EXE=$(compile_and_link "test_stdio_exit" "$TESTS_DIR/test_stdio_exit.c" \
                 "$GEN1_CC_EXE" "$AS_EXE" "$LD_EXE")
    SX_RC=$?
    SX_WHY="build"
    if [[ "$SX_RC" -eq 0 ]]; then
        (cd "$WORKDIR" && run_exe_rc "$SX_EXE" "$WORKDIR/test_stdio_exit.w.log" w stdio_exit.dat)
        SX_RC=$?; SX_WHY="w rc=$SX_RC"
    fi
    if [[ "$SX_RC" -eq 0 ]]; then
        (cd "$WORKDIR" && run_exe_rc "$SX_EXE" "$WORKDIR/test_stdio_exit.r.log" r stdio_exit.dat)
        SX_RC=$?; SX_WHY="the files left at exit: check $SX_RC"
    fi
    if [[ "$SX_RC" -eq 0 ]]; then
        (cd "$WORKDIR" && run_exe_rc "$SX_EXE" "$WORKDIR/test_stdio_exit.o.log" o)
        SX_RC=$?; SX_WHY="o rc=$SX_RC"
        if [[ "$SX_RC" -eq 0 ]] && ! grep -q "a line with no end" "$WORKDIR/test_stdio_exit.o.log"; then
            SX_RC=1; SX_WHY="stdout's last line was not written at exit"
        fi
    fi
    if [[ "$SX_RC" -eq 0 ]]; then
        (cd "$WORKDIR" && run_exe_rc "$SX_EXE" "$WORKDIR/test_stdio_exit.s.log" s)
        SX_RC=$?
        if [[ "$SX_RC" -eq 37 ]]; then SX_RC=0; else SX_WHY="exit(37) gave status $SX_RC"; SX_RC=1; fi
    fi
    set -e
    if [[ "$SX_RC" -eq 0 ]]; then
        printf "  %-30s PASS\n" "test_stdio_exit:"
        PASS=$((PASS + 1))
    else
        printf "  %-30s FAIL (%s)\n" "test_stdio_exit:" "$SX_WHY"
        FAIL=$((FAIL + 1))
    fi

    # GitHub issue 46: two initialized definitions are a redefinition.
    # p_error runs during parse, before the output file is opened.
    # test_two_init_zero is the case a `ps_ginit != 0` check would miss.
    for two in test_two_init test_two_init_zero; do
        TOTAL=$((TOTAL + 1))
        set +e
        run_exe_rc "$GEN1_CC_EXE" "$WORKDIR/${two}-gen1_cc.log" \
            "$TESTS_DIR/${two}.c" "$WORKDIR/${two}.s"
        TWO_RC=$?
        set -e
        if grep -q "redefinition of global" "$WORKDIR/${two}-gen1_cc.log" &&
           [[ ! -s "$WORKDIR/${two}.s" ]]; then
            printf "  %-30s PASS\n" "${two}:"
            PASS=$((PASS + 1))
        else
            printf "  %-30s FAIL (rc=%d)\n" "${two}:" "$TWO_RC"
            tail -n 20 "$WORKDIR/${two}-gen1_cc.log" >&2
            FAIL=$((FAIL + 1))
        fi
    done
fi

# ============================================================
# Step 3d: Fixed-point gate (optional slow test)
# Build gen2 with gen1, then gen3 with gen2, and require gen2 == gen3.
# ============================================================
if [[ "$RUN_FIXED_POINT" -eq 1 && -s "$GEN1_CC_EXE" ]]; then
    echo ""
    echo "=== Step 3d: Fixed-point gate (gen2 == gen3) ==="
    TOTAL=$((TOTAL + 1))

    # gen2/gen3 are STAGE08 codegen output: since the fallthrough-chain
    # layout landed, that codegen emits every conditional branch in the
    # single-bcond shape and relies on ASSEMBLER RELAXATION for the rare
    # target beyond +-4096 bytes.  stage07's frozen s32-as predates
    # relaxation and silently truncates the displacement (fp-gen2
    # jumped into string data at PC=0x20627572).  Build the stage08
    # assembler first and assemble gen2/gen3 with it; gen1 itself is
    # stage07 output and stays with stage07 tools.
    FP_AS_EXE="$WORKDIR/fp-s32-as.s32x"
    run_exe "$STAGE7_CC" "$WORKDIR/fp-s32-as-compile.log" "$TOOL_INC" "$SCRIPT_DIR/tools/s32-as.c" "$WORKDIR/fp-s32-as.s"
    if [[ -s "$WORKDIR/fp-s32-as.s" ]]; then
        run_exe "$AS_EXE" "$WORKDIR/fp-s32-as-assemble.log" "$WORKDIR/fp-s32-as.s" "$WORKDIR/fp-s32-as.s32o"
        run_exe "$LD_EXE" "$WORKDIR/fp-s32-as-link.log" \
            -o "$FP_AS_EXE" --mmio 64K \
            "$RUNTIME_CRT0" "$WORKDIR/fp-s32-as.s32o" "$LIBC_START_OBJ" "$RUNTIME_MMIO_NO_START_OBJ" \
            $BUILTINS64_OBJ $BUILTINS_FP64_OBJ $LIBC_OBJS
    fi
    if [[ ! -s "$FP_AS_EXE" ]]; then
        printf "  %-30s FAIL (fp assembler build)\n" "fixed-point:"
        FAIL=$((FAIL + 1))
        FP_AS_EXE=""
    fi

    S12CC_STATS=1 run_exe "$GEN1_CC_EXE" "$WORKDIR/fp-gen2-compile.log" "$STAGE_CC_SRC" "$WORKDIR/fp-gen2.s"
    if [[ ! -s "$WORKDIR/fp-gen2.s" ]]; then
        printf "  %-30s FAIL (compile)\n" "fixed-point:"
        FAIL=$((FAIL + 1))
    else
        if grep -Eq '^hir_burg|^hir_burg_select|^hir_imm_sel|^hir_iconst_use|^hir_codegen_li|^hir_iconst_nonimm_top_ops' "$WORKDIR/fp-gen2-compile.log"; then
            echo "  gen2 self-compile stats:"
            grep -E '^hir_burg|^hir_imm_sel|^hir_iconst_use|^hir_codegen_li|^hir_iconst_nonimm_top_ops|^  ' "$WORKDIR/fp-gen2-compile.log" | head -n 36
        fi
        run_exe "$FP_AS_EXE" "$WORKDIR/fp-gen2-assemble.log" "$WORKDIR/fp-gen2.s" "$WORKDIR/fp-gen2.s32o"
        if [[ ! -s "$WORKDIR/fp-gen2.s32o" ]]; then
            printf "  %-30s FAIL (assemble)\n" "fixed-point:"
            FAIL=$((FAIL + 1))
        else
            run_exe "$BIG_LD" "$WORKDIR/fp-gen2-link.log" \
                -o "$WORKDIR/fp-gen2.s32x" --mmio 64K --heap-size max --stack-size 16M --mem-size 1G \
                "$RUNTIME_CRT0" "$WORKDIR/fp-gen2.s32o" "$LIBC_START_OBJ" "$RUNTIME_MMIO_NO_START_OBJ" \
                $BUILTINS64_OBJ $BUILTINS_FP64_OBJ $LIBC_OBJS
            if [[ ! -s "$WORKDIR/fp-gen2.s32x" ]]; then
                printf "  %-30s FAIL (link)\n" "fixed-point:"
                FAIL=$((FAIL + 1))
            else
                S12CC_STATS=1 run_exe "$WORKDIR/fp-gen2.s32x" "$WORKDIR/fp-gen3-compile.log" "$STAGE_CC_SRC" "$WORKDIR/fp-gen3.s"
                if [[ ! -s "$WORKDIR/fp-gen3.s" ]]; then
                    printf "  %-30s FAIL (gen3 compile)\n" "fixed-point:"
                    FAIL=$((FAIL + 1))
                else
                    if grep -Eq '^hir_burg|^hir_burg_select|^hir_imm_sel|^hir_iconst_use|^hir_codegen_li|^hir_iconst_nonimm_top_ops' "$WORKDIR/fp-gen3-compile.log"; then
                        echo "  gen3 self-compile stats:"
                        grep -E '^hir_burg|^hir_imm_sel|^hir_iconst_use|^hir_codegen_li|^hir_iconst_nonimm_top_ops|^  ' "$WORKDIR/fp-gen3-compile.log" | head -n 36
                    fi
                    run_exe "$FP_AS_EXE" "$WORKDIR/fp-gen3-assemble.log" "$WORKDIR/fp-gen3.s" "$WORKDIR/fp-gen3.s32o"
                    if [[ ! -s "$WORKDIR/fp-gen3.s32o" ]]; then
                        printf "  %-30s FAIL (gen3 assemble)\n" "fixed-point:"
                        FAIL=$((FAIL + 1))
                    else
                        run_exe "$BIG_LD" "$WORKDIR/fp-gen3-link.log" \
                            -o "$WORKDIR/fp-gen3.s32x" --mmio 64K --heap-size max --stack-size 16M --mem-size 1G \
                            "$RUNTIME_CRT0" "$WORKDIR/fp-gen3.s32o" "$LIBC_START_OBJ" "$RUNTIME_MMIO_NO_START_OBJ" \
                            $BUILTINS64_OBJ $BUILTINS_FP64_OBJ $LIBC_OBJS
                        if [[ ! -s "$WORKDIR/fp-gen3.s32x" ]]; then
                            printf "  %-30s FAIL (gen3 link)\n" "fixed-point:"
                            FAIL=$((FAIL + 1))
                        elif cmp -s "$WORKDIR/fp-gen2.s32x" "$WORKDIR/fp-gen3.s32x"; then
                            printf "  %-30s PASS\n" "fixed-point:"
                            PASS=$((PASS + 1))
                        else
                            printf "  %-30s FAIL (gen2 != gen3)\n" "fixed-point:"
                            echo "    gen2: $(wc -c < "$WORKDIR/fp-gen2.s32x") bytes" >&2
                            echo "    gen3: $(wc -c < "$WORKDIR/fp-gen3.s32x") bytes" >&2
                            FAIL=$((FAIL + 1))
                        fi
                    fi
                fi
            fi
        fi
    fi
fi

# ============================================================
# Step 3b: Semantic equivalence smoke (stage07 vs stage08 cc)
# ============================================================
if [[ -s "$GEN1_CC_EXE" ]]; then
    echo ""
    echo "=== Step 3b: Semantic equivalence (stage07 vs gen1_cc) ==="

    # Deterministic no-libc cases.
    # Compare observable behavior (program return code) between compilers.
    cat > "$WORKDIR/sem_eq_01.c" <<'EOF'
int main(void){int x;x=0;for(x=0;x<100;x=x+1){}return x-100;}
EOF
    cat > "$WORKDIR/sem_eq_02.c" <<'EOF'
int main(void){int a;a=7;if((a*8)+(a*4)!=(a<<3)+(a<<2))return 1;return 0;}
EOF
    cat > "$WORKDIR/sem_eq_03.c" <<'EOF'
int f(int x){if(x<2)return x;return f(x-1)+f(x-2);} int main(void){return f(8)-21;}
EOF
    cat > "$WORKDIR/sem_eq_04.c" <<'EOF'
int main(void){int x;x=12345; if((x&-1)!=x)return 1; if((x|-1)!=-1)return 2; if((x^-1)!=~x)return 3; return 0;}
EOF
    cat > "$WORKDIR/sem_eq_05.c" <<'EOF'
int main(void){int i;int s;i=0;s=0;while(i<50){s=s+i;i=i+1;}if(s!=1225)return 1;return 0;}
EOF
    cat > "$WORKDIR/sem_eq_06.c" <<'EOF'
int main(void){int x;x=3; x=(x+5)+9; return x-17;}
EOF
    cat > "$WORKDIR/sem_eq_07.c" <<'EOF'
int g(int x){int i;int s;s=0;for(i=0;i<20;i=i+1){s=s+((x*3)+5);}return s;} int main(void){return g(7)-520;}
EOF
    cat > "$WORKDIR/sem_eq_08.c" <<'EOF'
int main(void){int i;int j;int s;int x;x=9;s=0;for(i=0;i<6;i=i+1){for(j=0;j<5;j=j+1){s=s+((x*4)-3)+i;}}return s-1065;}
EOF
    cat > "$WORKDIR/sem_eq_09.c" <<'EOF'
int side; int touch(int x){side=side+1; return x+side;} int main(void){int i;int s;side=0;s=0;for(i=0;i<10;i=i+1){s=s+touch(3);} if(side!=10)return 1; return s-85;}
EOF
    cat > "$WORKDIR/sem_eq_10.c" <<'EOF'
int g0; int main(void){int i;int s;g0=1;s=0;for(i=0;i<8;i=i+1){s=s+g0; if(i==3) g0=2;} return s-12;}
EOF
    cat > "$WORKDIR/sem_eq_11.c" <<'EOF'
int main(void){int i;int a;int b;a=1;b=2;for(i=0;i<50;i=i+1){if((i&1)==0)a=a+b;else b=b+a; if(a<0)a=a&32767; if(b<0)b=b&32767;}return (a^b)&255;}
EOF
    cat > "$WORKDIR/sem_eq_12.c" <<'EOF'
int main(void){int i;int x;int y;x=1234;y=77;for(i=0;i<40;i=i+1){x=((x<<2)+(x>>3))-(y<<1); y=(y+3)^(x&31);}return (x+y)&255;}
EOF

    # A long long function returning a narrower expression.  stage07 left
    # the pair's high register untouched (stage08's GitHub issue 13, ported
    # back to stage07's sema): f() came back as 1 with garbage above it.
    # This is the one shape that makes the two compilers disagree on a
    # program with no libc, so it belongs here rather than in a stage08
    # test -- stage08 has been right about it since 2026-08-30.
    cat > "$WORKDIR/sem_eq_13.c" <<'EOF'
long long f(void){return 1;} long long g(int a){return a+1;} int main(void){long long x;x=f();if(x!=1)return 1;x=g(41);if(x!=42)return 2;if(f()+g(0)!=2)return 3;return 0;}
EOF

    for src in \
        "$WORKDIR/sem_eq_01.c" \
        "$WORKDIR/sem_eq_02.c" \
        "$WORKDIR/sem_eq_03.c" \
        "$WORKDIR/sem_eq_04.c" \
        "$WORKDIR/sem_eq_05.c" \
        "$WORKDIR/sem_eq_06.c" \
        "$WORKDIR/sem_eq_13.c"; do
        name="$(basename "$src" .c)"
        TOTAL=$((TOTAL + 1))

        EXE_A=$(compile_and_link "${name}-s4" "$src" "$STAGE7_CC" "$AS_EXE" "$LD_EXE") || {
            printf "  %-30s FAIL (stage07 build)\n" "${name}:"
            FAIL=$((FAIL + 1))
            continue
        }
        EXE_B=$(compile_and_link "${name}-s5" "$src" "$GEN1_CC_EXE" "$AS_EXE" "$LD_EXE") || {
            printf "  %-30s FAIL (gen1_cc build)\n" "${name}:"
            FAIL=$((FAIL + 1))
            continue
        }

        set +e
        run_exe_rc "$EXE_A" "$WORKDIR/${name}-s4.run.log"
        RC_A=$?
        run_exe_rc "$EXE_B" "$WORKDIR/${name}-s5.run.log"
        RC_B=$?
        set -e

        if [[ "$RC_A" -eq 96 ]]; then RC_A=0; fi
        if [[ "$RC_B" -eq 96 ]]; then RC_B=0; fi

        if [[ "$RC_A" -eq "$RC_B" ]]; then
            printf "  %-30s PASS (rc=%d)\n" "${name}:" "$RC_A"
            PASS=$((PASS + 1))
        else
            printf "  %-30s FAIL (s4=%d, s5=%d)\n" "${name}:" "$RC_A" "$RC_B"
            echo "    stage07 run log:" >&2
            tail -n 20 "$WORKDIR/${name}-s4.run.log" >&2 || true
            echo "    stage08 run log:" >&2
            tail -n 20 "$WORKDIR/${name}-s5.run.log" >&2 || true
            FAIL=$((FAIL + 1))
        fi
    done
fi

# ============================================================
# Step 3c: Optimizer regression pack (stage07 vs stage08 cc)
# ============================================================
if [[ -s "$GEN1_CC_EXE" ]]; then
    echo ""
    echo "=== Step 3c: Optimizer regression pack ==="

    for src in \
        "$WORKDIR/sem_eq_07.c" \
        "$WORKDIR/sem_eq_08.c" \
        "$WORKDIR/sem_eq_09.c" \
        "$WORKDIR/sem_eq_10.c" \
        "$WORKDIR/sem_eq_11.c" \
        "$WORKDIR/sem_eq_12.c"; do
        name="$(basename "$src" .c)"
        TOTAL=$((TOTAL + 1))

        EXE_A=$(compile_and_link "${name}-s4" "$src" "$STAGE7_CC" "$AS_EXE" "$LD_EXE") || {
            printf "  %-30s FAIL (stage07 build)\n" "${name}:"
            FAIL=$((FAIL + 1))
            continue
        }
        EXE_B=$(compile_and_link "${name}-s5" "$src" "$GEN1_CC_EXE" "$AS_EXE" "$LD_EXE") || {
            printf "  %-30s FAIL (gen1_cc build)\n" "${name}:"
            FAIL=$((FAIL + 1))
            continue
        }

        set +e
        run_exe_rc "$EXE_A" "$WORKDIR/${name}-s4.run.log"
        RC_A=$?
        run_exe_rc "$EXE_B" "$WORKDIR/${name}-s5.run.log"
        RC_B=$?
        set -e

        if [[ "$RC_A" -eq 96 ]]; then RC_A=0; fi
        if [[ "$RC_B" -eq 96 ]]; then RC_B=0; fi

        if [[ "$RC_A" -eq "$RC_B" ]]; then
            printf "  %-30s PASS (rc=%d)\n" "${name}:" "$RC_A"
            PASS=$((PASS + 1))
        else
            printf "  %-30s FAIL (s4=%d, s5=%d)\n" "${name}:" "$RC_A" "$RC_B"
            echo "    stage07 run log:" >&2
            tail -n 20 "$WORKDIR/${name}-s4.run.log" >&2 || true
            echo "    stage08 run log:" >&2
            tail -n 20 "$WORKDIR/${name}-s5.run.log" >&2 || true
            FAIL=$((FAIL + 1))
        fi
    done
fi

# ============================================================
# Step 4: Build tools with stage07's s12cc
# ============================================================
echo ""
echo "=== Step 4: Build stage08 tools ==="

STAGE_AS_SRC="$SCRIPT_DIR/tools/s32-as.c"
STAGE_AR_SRC="$SCRIPT_DIR/tools/s32-ar.c"
STAGE_LD_SRC="$SCRIPT_DIR/tools/s32-ld.c"

# Build assembler
TOTAL=$((TOTAL + 1))
run_exe "$STAGE7_CC" "$WORKDIR/s32-as-compile.log" "$TOOL_INC" "$STAGE_AS_SRC" "$WORKDIR/s32-as.s"
if [[ ! -s "$WORKDIR/s32-as.s" ]]; then
    printf "  %-30s FAIL (compile)\n" "s32-as-build:"
    tail -n 20 "$WORKDIR/s32-as-compile.log" >&2
    FAIL=$((FAIL + 1))
else
    run_exe "$AS_EXE" "$WORKDIR/s32-as-assemble.log" "$WORKDIR/s32-as.s" "$WORKDIR/s32-as.s32o"
    if [[ ! -s "$WORKDIR/s32-as.s32o" ]]; then
        printf "  %-30s FAIL (assemble)\n" "s32-as-build:"
        FAIL=$((FAIL + 1))
    else
        run_exe "$LD_EXE" "$WORKDIR/s32-as-link.log" \
            -o "$WORKDIR/s32-as.s32x" --mmio 64K \
            "$RUNTIME_CRT0" "$WORKDIR/s32-as.s32o" "$LIBC_START_OBJ" "$RUNTIME_MMIO_NO_START_OBJ" \
            $BUILTINS64_OBJ $BUILTINS_FP64_OBJ $LIBC_OBJS
        if [[ ! -s "$WORKDIR/s32-as.s32x" ]]; then
            printf "  %-30s FAIL (link)\n" "s32-as-build:"
            FAIL=$((FAIL + 1))
        else
            printf "  %-30s PASS\n" "s32-as-build:"
            PASS=$((PASS + 1))
        fi
    fi
fi

# Build archiver
TOTAL=$((TOTAL + 1))
run_exe "$STAGE7_CC" "$WORKDIR/s32-ar-compile.log" "$TOOL_INC" "$STAGE_AR_SRC" "$WORKDIR/s32-ar.s"
if [[ ! -s "$WORKDIR/s32-ar.s" ]]; then
    printf "  %-30s FAIL (compile)\n" "s32-ar-build:"
    tail -n 20 "$WORKDIR/s32-ar-compile.log" >&2
    FAIL=$((FAIL + 1))
else
    run_exe "$AS_EXE" "$WORKDIR/s32-ar-assemble.log" "$WORKDIR/s32-ar.s" "$WORKDIR/s32-ar.s32o"
    if [[ ! -s "$WORKDIR/s32-ar.s32o" ]]; then
        printf "  %-30s FAIL (assemble)\n" "s32-ar-build:"
        FAIL=$((FAIL + 1))
    else
        run_exe "$LD_EXE" "$WORKDIR/s32-ar-link.log" \
            -o "$WORKDIR/s32-ar.s32x" --mmio 64K \
            "$RUNTIME_CRT0" "$WORKDIR/s32-ar.s32o" "$LIBC_START_OBJ" "$RUNTIME_MMIO_NO_START_OBJ" \
            $BUILTINS64_OBJ $BUILTINS_FP64_OBJ $LIBC_OBJS
        if [[ ! -s "$WORKDIR/s32-ar.s32x" ]]; then
            printf "  %-30s FAIL (link)\n" "s32-ar-build:"
            FAIL=$((FAIL + 1))
        else
            printf "  %-30s PASS\n" "s32-ar-build:"
            PASS=$((PASS + 1))
        fi
    fi
fi

# Build linker
TOTAL=$((TOTAL + 1))
run_exe "$STAGE7_CC" "$WORKDIR/s32-ld-compile.log" "$TOOL_INC" "$STAGE_LD_SRC" "$WORKDIR/s32-ld.s"
if [[ ! -s "$WORKDIR/s32-ld.s" ]]; then
    printf "  %-30s FAIL (compile)\n" "s32-ld-build:"
    tail -n 20 "$WORKDIR/s32-ld-compile.log" >&2
    FAIL=$((FAIL + 1))
else
    run_exe "$AS_EXE" "$WORKDIR/s32-ld-assemble.log" "$WORKDIR/s32-ld.s" "$WORKDIR/s32-ld.s32o"
    if [[ ! -s "$WORKDIR/s32-ld.s32o" ]]; then
        printf "  %-30s FAIL (assemble)\n" "s32-ld-build:"
        FAIL=$((FAIL + 1))
    else
        run_exe "$LD_EXE" "$WORKDIR/s32-ld-link.log" \
            -o "$WORKDIR/s32-ld.s32x" --mmio 64K \
            "$RUNTIME_CRT0" "$WORKDIR/s32-ld.s32o" "$LIBC_START_OBJ" "$RUNTIME_MMIO_NO_START_OBJ" \
            $BUILTINS64_OBJ $BUILTINS_FP64_OBJ $LIBC_OBJS
        if [[ ! -s "$WORKDIR/s32-ld.s32x" ]]; then
            printf "  %-30s FAIL (link)\n" "s32-ld-build:"
            FAIL=$((FAIL + 1))
        else
            printf "  %-30s PASS\n" "s32-ld-build:"
            PASS=$((PASS + 1))
        fi
    fi
fi

# ============================================================
# Step 5: End-to-end toolchain test
# Use gen1_cc + stage08 tools to compile/assemble/link/run a program
# ============================================================
STAGE_AS_EXE="$WORKDIR/s32-as.s32x"
STAGE_AR_EXE="$WORKDIR/s32-ar.s32x"
STAGE_LD_EXE="$WORKDIR/s32-ld.s32x"

if [[ -s "$GEN1_CC_EXE" && -s "$STAGE_AS_EXE" && -s "$STAGE_LD_EXE" ]]; then
    echo ""
    echo "=== Step 5: End-to-end toolchain test (gen1_cc + stage08 tools) ==="

    # Test: compile test_spike.c with gen1_cc, assemble with stage08 AS, link with stage08 LD.
    # test_kit_limits is here, not in the stage07-assembled list above: its
    # 255-character names and 5MB of data are past stage07's own tools.
    for tst in test_spike test_phase2 test_phase3 test_kit_limits; do
        TST_SRC="$TESTS_DIR/${tst}.c"
        [[ -f "$TST_SRC" ]] || continue
        TOTAL=$((TOTAL + 1))

        # Compile with gen1_cc
        run_exe "$GEN1_CC_EXE" "$WORKDIR/e2e-${tst}-cc.log" "$TST_SRC" "$WORKDIR/e2e-${tst}.s"
        if [[ ! -s "$WORKDIR/e2e-${tst}.s" ]]; then
            printf "  %-30s FAIL (compile)\n" "e2e-${tst}:"
            FAIL=$((FAIL + 1))
            continue
        fi

        # Assemble with stage08 AS
        run_exe "$STAGE_AS_EXE" "$WORKDIR/e2e-${tst}-as.log" "$WORKDIR/e2e-${tst}.s" "$WORKDIR/e2e-${tst}.s32o"
        if [[ ! -s "$WORKDIR/e2e-${tst}.s32o" ]]; then
            printf "  %-30s FAIL (assemble)\n" "e2e-${tst}:"
            FAIL=$((FAIL + 1))
            continue
        fi

        # Link with stage08 LD
        run_exe "$STAGE_LD_EXE" "$WORKDIR/e2e-${tst}-ld.log" \
            -o "$WORKDIR/e2e-${tst}.s32x" --mmio 64K \
            "$RUNTIME_CRT0" "$WORKDIR/e2e-${tst}.s32o" "$LIBC_START_OBJ" "$RUNTIME_MMIO_NO_START_OBJ" \
            $BUILTINS64_OBJ $BUILTINS_FP64_OBJ $LIBC_OBJS
        if [[ ! -s "$WORKDIR/e2e-${tst}.s32x" ]]; then
            printf "  %-30s FAIL (link)\n" "e2e-${tst}:"
            FAIL=$((FAIL + 1))
            continue
        fi

        # Run
        set +e
        run_exe_rc "$WORKDIR/e2e-${tst}.s32x" "$WORKDIR/e2e-${tst}-run.log"
        RUN_RC=$?
        set -e
        if [[ "$RUN_RC" -eq 0 ]]; then
            printf "  %-30s PASS\n" "e2e-${tst}:"
            PASS=$((PASS + 1))
        else
            printf "  %-30s FAIL (rc=%d)\n" "e2e-${tst}:" "$RUN_RC"
            cat "$WORKDIR/e2e-${tst}-run.log" >&2
            FAIL=$((FAIL + 1))
        fi
    done

    # Test: s32-ld --heap-size moves the MMIO window up.  The same
    # object must fail to get its block at the default gap (exit 3) and
    # succeed at 96M; at 300M the address space grows past 256MB (the
    # stack at its top, docs/plans/memory-size.md) and it succeeds there
    # too; a heap that takes the space past 2GB is refused.
    TST_SRC="$TESTS_DIR/test_heap_size.c"
    if [[ -f "$TST_SRC" ]]; then
        TOTAL=$((TOTAL + 1))
        HS_OK=1
        run_exe "$GEN1_CC_EXE" "$WORKDIR/e2e-heap-cc.log" "$TST_SRC" "$WORKDIR/e2e-heap.s"
        run_exe "$STAGE_AS_EXE" "$WORKDIR/e2e-heap-as.log" "$WORKDIR/e2e-heap.s" "$WORKDIR/e2e-heap.s32o"
        for hs in default 96M 300M 2047M; do
            HS_ARG=()
            [[ "$hs" == default ]] || HS_ARG=(--heap-size "$hs")
            set +e
            "$EMU" "$STAGE_LD_EXE" -o "$WORKDIR/e2e-heap-$hs.s32x" --mmio 64K "${HS_ARG[@]}" \
                "$RUNTIME_CRT0" "$WORKDIR/e2e-heap.s32o" "$LIBC_START_OBJ" "$RUNTIME_MMIO_NO_START_OBJ" \
                $BUILTINS64_OBJ $BUILTINS_FP64_OBJ $LIBC_OBJS >"$WORKDIR/e2e-heap-$hs-ld.log" 2>&1
            set -e
            if [[ "$hs" == 2047M ]]; then
                [[ -s "$WORKDIR/e2e-heap-$hs.s32x" ]] && HS_OK=0
                grep -q "more than 2GB" "$WORKDIR/e2e-heap-$hs-ld.log" || HS_OK=0
                continue
            fi
            if [[ ! -s "$WORKDIR/e2e-heap-$hs.s32x" ]]; then HS_OK=0; continue; fi
            set +e
            run_exe_rc "$WORKDIR/e2e-heap-$hs.s32x" "$WORKDIR/e2e-heap-$hs-run.log"
            RUN_RC=$?
            set -e
            if [[ "$hs" == default && "$RUN_RC" -ne 3 ]]; then HS_OK=0; fi
            if [[ "$hs" != default && "$RUN_RC" -ne 0 ]]; then HS_OK=0; fi
        done
        # a size past 2GB, or one that is not a size, is refused: 5000M
        # wrapped to some 900MB, and --mmio 64Q was no window at all
        set +e
        "$EMU" "$STAGE_LD_EXE" -o "$WORKDIR/e2e-heap-bad.s32x" --mmio 64K --heap-size 5000M \
            "$RUNTIME_CRT0" "$WORKDIR/e2e-heap.s32o" >"$WORKDIR/e2e-heap-bad-ld.log" 2>&1
        grep -q "bad --heap-size" "$WORKDIR/e2e-heap-bad-ld.log" || HS_OK=0
        "$EMU" "$STAGE_LD_EXE" -o "$WORKDIR/e2e-heap-bad.s32x" --mmio 64Q \
            "$RUNTIME_CRT0" "$WORKDIR/e2e-heap.s32o" >"$WORKDIR/e2e-heap-bad-ld.log" 2>&1
        grep -q "bad --mmio" "$WORKDIR/e2e-heap-bad-ld.log" || HS_OK=0
        set -e
        if [[ "$HS_OK" -eq 1 ]]; then
            printf "  %-30s PASS\n" "e2e-heap-size:"
            PASS=$((PASS + 1))
        else
            printf "  %-30s FAIL\n" "e2e-heap-size:"
            FAIL=$((FAIL + 1))
        fi
    fi

    # cc's messages, as the C manual shows them: the file, the line, and
    # what was expected (they gave token numbers, "expected token 56 got
    # 31"; a missing header no line; a return's warning the next line's
    # number); an unknown option or a third file name refused
    TOTAL=$((TOTAL + 1))
    MSG_OK=1
    set +e
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_syntax.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1
    grep -qxF "$TESTS_DIR/msg_syntax.c:4: error: expected ';' before 'return'" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_include.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1
    grep -qxF "$TESTS_DIR/msg_include.c:2: error: cannot find include file \"nosuch.h\"" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_return.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1
    grep -qxF "$TESTS_DIR/msg_return.c:7: warning: conversion discards qualifiers from the pointed-to type" "$WORKDIR/msg.log" || MSG_OK=0
    # a character not C's ended the file, and what came before was compiled
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_stray.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_stray.c:5: error: stray '@' in the program" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_longname.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_longname.c:3: error: identifier longer than 255 characters" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_suffix.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_suffix.c:1: error: invalid suffix 'uu' on integer constant" "$WORKDIR/msg.log" || MSG_OK=0
    # the preprocessor's (C manual chapter 4): each was taken in silence
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_args.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_args.c:3: error: too few arguments to function-like macro" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_ifdef.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_ifdef.c:2: error: macro name missing" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_ifdiv.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_ifdiv.c:4: error: division by zero in #if expression" "$WORKDIR/msg.log" || MSG_OK=0
    # the types' (C manual chapter 5): the first two were taken, the
    # third said nothing
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_fnptr.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_fnptr.c:3: error: conversion between incompatible pointer types" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_enum.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_enum.c:3: error: incomplete global type" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_tentative.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_tentative.c:2: warning: tentative array definition assumed to have one element" "$WORKDIR/msg.log" || MSG_OK=0
    # the expressions' (C manual chapter 6): both were taken
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_addr.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_addr.c:3: error: cannot take the address of an rvalue" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_condtype.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_condtype.c:4: error: incompatible operand types in ?:" "$WORKDIR/msg.log" || MSG_OK=0
    # the declarations' (C manual chapter 7): the first made count
    # external, the second was taken in silence
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_linkage.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_linkage.c:2: error: non-static declaration follows static declaration" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_zeroarr.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_zeroarr.c:1: warning: zero size arrays are an extension" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_enumdup.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_enumdup.c:1: error: redefinition of enumerator" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_constparam.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_constparam.c:3: error: expression is not assignable (not a modifiable lvalue)" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_sassert.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_sassert.c:1: error: static assertion failed: need 64-bit ints" "$WORKDIR/msg.log" || MSG_OK=0
    # the statements' (C manual chapter 8): clang's default warnings,
    # none of which stage08 gave, and two declarations where only a
    # statement may go
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_stmtwarn.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_stmtwarn.c:7: warning: non-void function does not return a value in all control paths" "$WORKDIR/msg.log" || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_stmtwarn.c:12: warning: for loop has empty body" "$WORKDIR/msg.log" || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_stmtwarn.c:18: warning: using the result of an assignment as a condition without parentheses" "$WORKDIR/msg.log" || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_stmtwarn.c:20: warning: equality comparison result unused" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_declstmt.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_declstmt.c:4: error: a declaration is not a statement" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_forstatic.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_forstatic.c:3: error: declaration of non-local variable in 'for' loop" "$WORKDIR/msg.log" || MSG_OK=0
    # the functions' (C manual chapter 9)
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_fnwarn.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_fnwarn.c:6: warning: function 'stop' declared 'noreturn' should not return" "$WORKDIR/msg.log" || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_fnwarn.c:7: warning: function declared 'noreturn' should not return" "$WORKDIR/msg.log" || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_fnwarn.c:14: warning: second argument to 'va_arg' is of promotable type 'char'; this va_arg has undefined behavior because arguments will be promoted to 'int'" "$WORKDIR/msg.log" || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_fnwarn.c:23: warning: function 'missing' has internal linkage but is not defined" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_mainret.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_mainret.c:2: error: 'main' must return 'int'" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_vastart.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_vastart.c:6: error: 'va_start' used in function with fixed args" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_staticfn.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_staticfn.c:3: error: static declaration of 'helper' follows non-static declaration" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_paramredef.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_paramredef.c:3: error: redefinition of 'a'" "$WORKDIR/msg.log" || MSG_OK=0
    # the library's framework (C manual chapter 10)
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_kindclash.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_kindclash.c:2: error: redefinition of 'count' as different kind of symbol" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_nobool.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_nobool.c:3: error: undeclared identifier 'bool'" "$WORKDIR/msg.log" || MSG_OK=0
    # appendix B's: a byte that is no UTF-8 in a narrow literal is kept,
    # and warned of; it was kept in silence
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_badbyte.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_badbyte.c:3: warning: illegal character encoding in string literal" "$WORKDIR/msg.log" || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_badbyte.c:4: warning: illegal character encoding in character literal" "$WORKDIR/msg.log" || MSG_OK=0
    # #pragma pack's, clang's: it was skipped (selfhost ISSUES-147)
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_pragma_pack.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_pragma_pack.c:2: warning: expected #pragma pack parameter to be '1', '2', '4', '8', or '16'" "$WORKDIR/msg.log" || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_pragma_pack.c:3: warning: #pragma pack(pop, ...) failed: stack empty" "$WORKDIR/msg.log" || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_pragma_pack.c:4: warning: missing '(' after '#pragma pack' - ignoring" "$WORKDIR/msg.log" || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_pragma_pack.c:5: warning: unknown action for '#pragma pack' - ignored" "$WORKDIR/msg.log" || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_pragma_pack.c:7: warning: value of #pragma pack(show) == 2" "$WORKDIR/msg.log" || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_pragma_pack.c:8: warning: the current #pragma pack alignment value is modified in the included file" "$WORKDIR/msg.log" || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_pragma_pack.c:6: warning: unterminated '#pragma pack (push, ...)' at end of file" "$WORKDIR/msg.log" || MSG_OK=0
    # #pragma STDC's, clang's: all were taken in silence (selfhost ISSUES-148)
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_pragma_stdc.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_pragma_stdc.c:2: warning: unknown pragma in STDC namespace" "$WORKDIR/msg.log" || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_pragma_stdc.c:3: warning: expected 'ON' or 'OFF' or 'DEFAULT' in pragma" "$WORKDIR/msg.log" || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_pragma_stdc.c:4: warning: expected 'ON' or 'OFF' or 'DEFAULT' in pragma" "$WORKDIR/msg.log" || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_pragma_stdc.c:5: warning: '#pragma FENV_ACCESS' is not supported on this target - ignored" "$WORKDIR/msg.log" || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_pragma_stdc.c:6: warning: '#pragma FENV_ROUND' is not supported on this target - ignored" "$WORKDIR/msg.log" || MSG_OK=0
    [ "$(grep -c warning "$WORKDIR/msg.log")" = 5 ] || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_pragma_stdc_extra.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_pragma_stdc_extra.c:4: warning: expected end of directive in pragma" "$WORKDIR/msg.log" || MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_pragma_stdc_extra.c:4: error: expected expression" "$WORKDIR/msg.log" || MSG_OK=0
    # the limits' (C manual appendix A): the name was cut to 511, and
    # is refused, told against the file the #line is in
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_linename.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -qxF "$TESTS_DIR/msg_linename.c:3: error: #line file name longer than 511 characters" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" -O2 "$TESTS_DIR/msg_return.c" "$WORKDIR/msg.s" >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -q "unknown option -O2" "$WORKDIR/msg.log" || MSG_OK=0
    "$EMU" "$GEN1_CC_EXE" "$TESTS_DIR/msg_return.c" "$WORKDIR/msg.s" extra >"$WORKDIR/msg.log" 2>&1 && MSG_OK=0
    grep -q "a third file name" "$WORKDIR/msg.log" || MSG_OK=0
    set -e
    if [[ "$MSG_OK" -eq 1 ]]; then
        printf "  %-30s PASS\n" "e2e-messages:"
        PASS=$((PASS + 1))
    else
        printf "  %-30s FAIL\n" "e2e-messages:"
        cat "$WORKDIR/msg.log" >&2
        FAIL=$((FAIL + 1))
    fi

    # Test: use stage08 archiver to create a libc archive, then link with it
    if [[ -s "$STAGE_AR_EXE" ]]; then
        TOTAL=$((TOTAL + 1))
        echo ""
        echo "  --- Archive test: s32-ar creates libc.s32a, link with it ---"

        # Create archive from libc objects
        run_exe "$STAGE_AR_EXE" "$WORKDIR/e2e-ar.log" \
            rcs "$WORKDIR/e2e-libc.s32a" $LIBC_OBJS
        if [[ ! -s "$WORKDIR/e2e-libc.s32a" ]]; then
            printf "  %-30s FAIL (archive)\n" "e2e-archive:"
            tail -n 20 "$WORKDIR/e2e-ar.log" >&2
            FAIL=$((FAIL + 1))
        else
            # Compile test_spike with gen1_cc, assemble with stage08 AS, link with archive
            run_exe "$GEN1_CC_EXE" "$WORKDIR/e2e-ar-cc.log" "$TESTS_DIR/test_spike.c" "$WORKDIR/e2e-ar-test.s"
            run_exe "$STAGE_AS_EXE" "$WORKDIR/e2e-ar-as.log" "$WORKDIR/e2e-ar-test.s" "$WORKDIR/e2e-ar-test.s32o"
            run_exe "$STAGE_LD_EXE" "$WORKDIR/e2e-ar-ld.log" \
                -o "$WORKDIR/e2e-ar-test.s32x" --mmio 64K \
                "$RUNTIME_CRT0" "$WORKDIR/e2e-ar-test.s32o" "$LIBC_START_OBJ" "$RUNTIME_MMIO_NO_START_OBJ" \
                $BUILTINS64_OBJ $BUILTINS_FP64_OBJ "$WORKDIR/e2e-libc.s32a"
            if [[ ! -s "$WORKDIR/e2e-ar-test.s32x" ]]; then
                printf "  %-30s FAIL (link with archive)\n" "e2e-archive:"
                FAIL=$((FAIL + 1))
            else
                set +e
                run_exe_rc "$WORKDIR/e2e-ar-test.s32x" "$WORKDIR/e2e-ar-run.log"
                RUN_RC=$?
                set -e
                if [[ "$RUN_RC" -eq 0 ]]; then
                    printf "  %-30s PASS\n" "e2e-archive:"
                    PASS=$((PASS + 1))
                else
                    printf "  %-30s FAIL (rc=%d)\n" "e2e-archive:" "$RUN_RC"
                    cat "$WORKDIR/e2e-ar-run.log" >&2
                    FAIL=$((FAIL + 1))
                fi
            fi
        fi
    fi
fi

# ============================================================
# Final report
# ============================================================
echo ""
if [[ "$FAIL" -eq 0 ]]; then
    echo "OK: stage08 ($PASS/$TOTAL tests passed)"
else
    echo "FAIL: stage08 ($PASS/$TOTAL tests passed, $FAIL failed)" >&2
    exit 1
fi

if [[ "$SHAPE_WARN" -gt 0 ]]; then
    if [[ -f "$SHAPE_WARN_FILE" ]]; then
        SHAPE_WARN=$(wc -l < "$SHAPE_WARN_FILE")
    fi
    echo "WARN: shape checks reported opportunities in $SHAPE_WARN compilations"
    if [[ "$STRICT_SHAPE" -eq 0 ]]; then
        echo "      rerun with --strict-shape to make these fatal"
    fi
fi

echo "Artifacts: $WORKDIR"
