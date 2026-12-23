#!/bin/bash

# SLOW-32 N-way differential harness
#
# Runs every regression test binary under all available execution engines and
# diffs their outputs against the reference interpreter. This is the guard
# against semantic drift between the independently hand-written engines
# (slow32, slow32-fast, slow32-dbt, qemu-system-slow32).
#
# Engines:
#   slow32       reference interpreter      output + exit code compared
#   slow32-fast  predecoded interpreter     output + exit code compared
#   slow32-dbt   dynamic binary translator  output + exit code compared
#   dbt-blocks   the DBT, S32_FTIER=off     output + exit code compared
#                (not when S32_FTIER is set: the one DBT leg then runs that)
#   qemu         qemu-system-slow32 (TCG)   output + exit code compared
#
# Missing engines are reported as loud SKIPs, never silently dropped.
# QEMU takes a test's args.txt in -append (run_engine).
# A test's env.txt (NAME=value lines) is every engine's environment.
#
# Usage: ./run-differential.sh [test-name ...]
#   With no arguments, runs every test in tests/.
#   Test binaries are taken from results/<test>/test.s32x; missing ones,
#   and ones older than a file of their test or than the compiler,
#   assembler, linker or runtime that built them, are (re)built via
#   ./run-tests.sh <test>. REBUILD=1 forces a rebuild.
#
# Env overrides: SLOW32, SLOW32_FAST, SLOW32_DBT, QEMU_S32, TIMEOUT (secs).
#
# Exit codes: 0 all engines agree, 1 divergence found, 2 setup error.

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
SLOW32_BASE="$(cd "$SCRIPT_DIR/.." && pwd)"

SLOW32="${SLOW32:-$SLOW32_BASE/tools/emulator/slow32}"
SLOW32_FAST="${SLOW32_FAST:-$SLOW32_BASE/tools/emulator/slow32-fast}"
SLOW32_DBT="${SLOW32_DBT:-$SLOW32_BASE/tools/dbt/slow32-dbt}"
QEMU_S32="${QEMU_S32:-$HOME/qemu/build/qemu-system-slow32}"

# What run-tests.sh builds with (same defaults, same overrides): a binary
# older than any of these is stale.
LLVM_BIN="${LLVM_BIN:-$HOME/llvm-project/build/bin}"
BUILD_INPUTS=(
    "${CLANG:-$LLVM_BIN/clang}" "${CLANGXX:-$LLVM_BIN/clang++}" "${LLC:-$LLVM_BIN/llc}"
    "${ASSEMBLER:-$SLOW32_BASE/tools/assembler/slow32asm}"
    "${LINKER:-$SLOW32_BASE/tools/linker/s32-ld}"
    "$SLOW32_BASE"/runtime/crt0.s32o "$SLOW32_BASE"/runtime/*.s32a
    "$SLOW32_BASE"/runtime/locales.s32o
)

TEST_DIR="$SCRIPT_DIR/tests"
RESULTS_DIR="$SCRIPT_DIR/results"
TIMEOUT="${TIMEOUT:-10}"

RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
NC='\033[0m'

if [ ! -x "$SLOW32" ]; then
    echo "ERROR: reference interpreter not found: $SLOW32" >&2
    exit 2
fi

# Engine roster: name|path|compare-exit-code
ENGINES=()
SKIPPED_ENGINES=()
for spec in "slow32-fast|$SLOW32_FAST|1" \
            "slow32-dbt|$SLOW32_DBT|1" \
            "dbt-blocks|$SLOW32_DBT|1" \
            "qemu|$QEMU_S32|1"; do
    name="${spec%%|*}"
    path="$(echo "$spec" | cut -d'|' -f2)"
    # the DBT without its function tier, unless S32_FTIER says what to run
    [ "$name" = dbt-blocks ] && [ -n "${S32_FTIER+set}" ] && continue
    if [ -x "$path" ]; then
        ENGINES+=("$spec")
    else
        SKIPPED_ENGINES+=("$name ($path)")
    fi
done

if [ ${#ENGINES[@]} -eq 0 ]; then
    echo "ERROR: no engines to compare against the reference" >&2
    exit 2
fi

echo "Reference: $SLOW32"
echo "Engines under test:"
for spec in "${ENGINES[@]}"; do
    echo "  ${spec%%|*}: $(echo "$spec" | cut -d'|' -f2)"
done
if [ ${#SKIPPED_ENGINES[@]} -gt 0 ]; then
    for s in "${SKIPPED_ENGINES[@]}"; do
        echo -e "  ${YELLOW}SKIPPED ENGINE${NC}: $s -- not built/available on this host"
    done
fi
echo "(not runnable on this host: s32fast-hir / cross-compiled emulators are Linux ELF)"
echo ""

# Strip per-engine banners and stats so only guest output remains.
# Memory-fault reports are canonicalized to "FAULT addr=0x..." so the same
# fault with different wording agrees, while a missing fault or a different
# fault address still diverges. Reported PCs are dropped: engines with native
# intrinsic stubs (dbt, qemu) have no guest PC at the fault point.
normalize_output() {
    sed \
        -e 's/\r$//' \
        -e 's/^Memory fault: Failed to .* bytes at \(0x[0-9A-Fa-f]*\).*/FAULT addr=\1/' \
        -e 's/^Error: .* out of bounds at \(0x[0-9A-Fa-f]*\).*/FAULT addr=\1/' \
        -e 's/^Error: .* out of bounds or to protected memory at \(0x[0-9A-Fa-f]*\).*/FAULT addr=\1/' \
        -e 's/^DBT: Memory fault at PC=[0-9xA-Fa-f]*, addr=\(0x[0-9A-Fa-f]*\).*/FAULT addr=\1/' \
        -e 's/^Unknown opcode: 0x[0-9A-Fa-f]* at PC=\(0x[0-9A-Fa-f]*\).*/ILLEGAL pc=\1/' \
        -e 's/^Invalid instruction at PC \(0x[0-9A-Fa-f]*\).*/ILLEGAL pc=\1/' \
        -e 's/^DBT: Illegal instruction at PC=\(0x[0-9A-Fa-f]*\).*/ILLEGAL pc=\1/' \
        -e '/^Starting execution/d' \
        -e '/^MMIO enabled/d' \
        -e '/^HALT at/d' \
        -e '/^Program halted/d' \
        -e '/^Exit code:/d' \
        -e '/^Instructions executed/d' \
        -e '/^Simulated cycles:/d' \
        -e '/^Wall time:/d' \
        -e '/^Performance:/d' \
        -e '/^Cycles:/d' \
        -e '/instructions\/second/d' \
        -e '/^slow32: native intrinsics detected:/d' \
        -e '/^slow32: math intercepts:/d' \
        -e '/^  mem[a-z]*:  *0x[0-9a-f]*$/d' \
        -e '/^  strlen:  *0x[0-9a-f]*$/d' \
    | awk '
        # Engines print fault addresses in mixed hex case; fold canonicalized
        # fault lines to lowercase so 0x2000000F and 0x2000000f agree.
        /^FAULT addr=/ || /^ILLEGAL pc=/ { $0 = tolower($0) }
        { lines[NR] = $0; if ($0 ~ /[^[:space:]]/) last = NR }
        END { for (i = 1; i <= last; i++) print lines[i] }
    '
}

TOTAL=0
AGREE=0
DIVERGED=0
SKIPPED=0
DIVERGED_TESTS=()

# Divergences that are understood and accepted. These four disagree only when
# qemu is in the comparison: qemu and the DBT dispatch memcpy/memset/strlen to
# native host stubs, so an out-of-bounds access faults at a different
# granularity (and without a guest PC) than the interpreter walking bytes. The
# same four, and only these four, diverge identically on arm64 and x86-64, and
# all four agree when qemu is dropped — confirming host-arch and DBT are not
# involved.
#
# Only honored under ALLOW_KNOWN_DIVERGENCES=1 (CI sets it) so that an
# interactive run still reports them. A divergence outside this list always
# fails, so a new bug cannot hide behind the allowlist.
# History: bug-dbt-intrinsic-bounds* diverged on two engines.  The DBT half
# (A64 stubs stored EXIT_REASON into exit_info) was fixed in Pack B,
# 2026-08.  The qemu half -- qemu exited silently on an out-of-bounds
# access, never refused a store into code, and probed memcpy's destination
# before its source -- was fixed 2026-10-03 with the host-side pass
# (docs/SPEC.md 7.2), and every engine now agrees on all of them.  Keep
# this list empty; a divergence that has to be lived with goes here with
# its reason, and the harness is rerun before believing it.
KNOWN_DIVERGENT=""

with_stdin() {
    # Run "$@" with the test's stdin: /dev/null, unless the test has a
    # stdin.sh, whose output is piped in (it may pause before writing: an
    # fd that is not readable yet, for wait-for-any tests).
    if [ -n "$STDIN_SH" ]; then
        "$@" < <(bash "$STDIN_SH")
    else
        "$@" </dev/null
    fi
}

run_engine() {
    # $1 engine name, $2 engine path, $3 s32x, $4 out-file, then guest args
    local name="$1" path="$2" s32x="$3" out="$4"
    shift 4
    local rc=0
    # A test's inject.py is its tube viewer, as in run-tests.sh: one per
    # engine run, on that run's own port file.  Without it every engine of
    # feature-tube-vec-keys printed "no viewer" -- the test's own failure --
    # and agreed (2026-11-19).
    local viewer_pid="" viewer_env=()
    if [ -n "$INJECT_PY" ] && [ "$name" != "qemu" ]; then
        rm -f "$out.port"
        python3 "$INJECT_PY" "$out.port" >"$out.inject" 2>&1 &
        viewer_pid=$!
        viewer_env=(S32_TUBE_PORT="$out.port")
    fi
    [ "$name" = dbt-blocks ] && viewer_env+=(S32_FTIER=off)
    if [ "$name" = "qemu" ]; then
        # The guest's arguments go in -append, which qemu splits as a shell
        # would (g_shell_parse_argv): each one single-quoted.
        local append=() q="'\\''" a quoted=""
        for a in "$@"; do quoted="$quoted '${a//\'/$q}'"; done
        [ $# -gt 0 ] && append=(-append "${quoted# }")
        with_stdin env "${TEST_ENV[@]}" timeout "$TIMEOUT" "$path" -machine slow32-tcg -nographic -monitor none \
            -kernel "$s32x" "${append[@]}" >"$out" 2>&1 || rc=$?
    else
        with_stdin env "${TEST_ENV[@]}" "${viewer_env[@]}" timeout "$TIMEOUT" "$path" "$s32x" "$@" >"$out" 2>&1 || rc=$?
    fi
    if [ -n "$viewer_pid" ]; then
        kill "$viewer_pid" 2>/dev/null
        wait "$viewer_pid" 2>/dev/null
    fi
    echo "$rc"
}

run_test() {
    local test_name="$1"
    local test_path="$TEST_DIR/$test_name"
    local result_path="$RESULTS_DIR/$test_name"
    local s32x="$result_path/test.s32x"
    local diff_dir="$result_path/diff"

    TOTAL=$((TOTAL + 1))
    printf "%-34s " "$test_name:"

    if [ ! -f "$test_path/test.c" ] && [ ! -f "$test_path/test.cpp" ] && [ ! -f "$test_path/test.s" ]; then
        # Same rule as run-tests.sh: a case directory with no source is a
        # broken case, not an absent one, and a yellow line is not loud
        # enough to notice.
        echo -e "${RED}DIVERGE${NC} (no test source -- source missing?)"
        DIVERGED=$((DIVERGED + 1))
        DIVERGED_TESTS+=("$test_name")
        return
    fi

    local stale=
    if [ -f "$s32x" ]; then
        local f
        for f in "${BUILD_INPUTS[@]}"; do
            [ "$f" -nt "$s32x" ] && { stale=1; break; }
        done
        [ -n "$(find "$test_path" -type f -newer "$s32x" | head -1)" ] && stale=1
    fi
    if [ ! -f "$s32x" ] || [ -n "$stale" ] || [ -n "$REBUILD" ]; then
        rm -f "$s32x"
        (cd "$SCRIPT_DIR" && ./run-tests.sh "$test_name" >/dev/null 2>&1)
        if [ ! -f "$s32x" ]; then
            echo -e "${YELLOW}SKIP${NC} (no test.s32x; build failed?)"
            SKIPPED=$((SKIPPED + 1))
            return
        fi
    fi

    STDIN_SH=""
    if [ -f "$test_path/stdin.sh" ]; then
        STDIN_SH="$test_path/stdin.sh"
    fi
    INJECT_PY=""
    if [ -f "$test_path/inject.py" ]; then
        if ! command -v python3 >/dev/null 2>&1; then
            echo -e "${YELLOW}SKIP${NC} (python3 unavailable, needed by inject.py)"
            SKIPPED=$((SKIPPED + 1))
            return
        fi
        INJECT_PY="$test_path/inject.py"
    fi
    local run_args=()
    if [ -f "$test_path/args.txt" ]; then
        while IFS= read -r line || [ -n "$line" ]; do
            run_args+=("$line")
        done < "$test_path/args.txt"
    fi
    # env.txt: the guest's environment beyond the harness's, as run-tests.sh
    TEST_ENV=()
    if [ -f "$test_path/env.txt" ]; then
        while IFS= read -r line || [ -n "$line" ]; do
            [ -n "$line" ] && TEST_ENV+=("$line")
        done < "$test_path/env.txt"
    fi

    mkdir -p "$diff_dir"

    local ref_rc
    ref_rc=$(run_engine ref "$SLOW32" "$s32x" "$diff_dir/ref.out" "${run_args[@]}")
    normalize_output < "$diff_dir/ref.out" > "$diff_dir/ref.norm"
    # Only a timeout (124) means the reference did not finish: 128+N is
    # also a guest fault's exit status (docs/SPEC.md 7.2), and those are
    # compared like any other result.
    if [ "$ref_rc" -eq 124 ]; then
        echo -e "${YELLOW}SKIP${NC} (reference timeout, rc=$ref_rc)"
        SKIPPED=$((SKIPPED + 1))
        return
    fi

    local verdict="agree"
    local details=""
    for spec in "${ENGINES[@]}"; do
        local name path cmp_rc
        name="${spec%%|*}"
        path="$(echo "$spec" | cut -d'|' -f2)"
        cmp_rc="$(echo "$spec" | cut -d'|' -f3)"

        if [ "$name" = "qemu" ] && [ -f "$test_path/skip_qemu" ]; then
            # the file's first line says why; empty, the tube tests' reason
            local why
            why="$(head -n 1 "$test_path/skip_qemu")"
            details="$details [qemu: skipped, ${why:-no guest surface}]"
            continue
        fi

        local rc
        rc=$(run_engine "$name" "$path" "$s32x" "$diff_dir/$name.out" "${run_args[@]}")
        normalize_output < "$diff_dir/$name.out" > "$diff_dir/$name.norm"

        if ! cmp -s "$diff_dir/ref.norm" "$diff_dir/$name.norm"; then
            verdict="diverge"
            details="$details [$name: OUTPUT differs, see $diff_dir/{ref,$name}.norm]"
        elif [ "$cmp_rc" = "1" ] && [ "$rc" != "$ref_rc" ]; then
            verdict="diverge"
            details="$details [$name: exit $rc vs ref $ref_rc]"
        fi
    done

    if [ "$verdict" = "agree" ]; then
        echo -e "${GREEN}AGREE${NC}$details"
        AGREE=$((AGREE + 1))
    else
        echo -e "${RED}DIVERGE${NC}$details"
        DIVERGED=$((DIVERGED + 1))
        DIVERGED_TESTS+=("$test_name")
    fi
}

if [ $# -gt 0 ]; then
    for test in "$@"; do
        run_test "$test"
    done
else
    for test in $(ls "$TEST_DIR" | sort); do
        run_test "$test"
    done
fi

echo ""
echo "================================================="
echo "Differential results: $AGREE agree, $DIVERGED diverged, $SKIPPED skipped (of $TOTAL)"
if [ ${#SKIPPED_ENGINES[@]} -gt 0 ]; then
    echo -e "${YELLOW}NOTE${NC}: engines not compared this run: ${SKIPPED_ENGINES[*]}"
fi
if [ $DIVERGED -gt 0 ]; then
    echo -e "${RED}Divergent tests:${NC} ${DIVERGED_TESTS[*]}"
    if [ -n "${ALLOW_KNOWN_DIVERGENCES:-}" ]; then
        UNEXPECTED=()
        for t in "${DIVERGED_TESTS[@]}"; do
            if ! echo "$KNOWN_DIVERGENT" | grep -qx "$t"; then
                UNEXPECTED+=("$t")
            fi
        done
        if [ ${#UNEXPECTED[@]} -eq 0 ]; then
            echo -e "${YELLOW}All divergences are known/accepted${NC} (ALLOW_KNOWN_DIVERGENCES)."
            exit 0
        fi
        echo -e "${RED}UNEXPECTED divergences:${NC} ${UNEXPECTED[*]}"
    fi
    exit 1
fi
echo -e "${GREEN}All engines agree.${NC}"
exit 0
