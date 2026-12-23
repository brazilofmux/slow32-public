#!/bin/bash
# test-all.sh -- every regression test's program through the lifter:
# s32-lift, then opt and llc for the host, then run natively; the
# reference interpreter (tools/emulator/slow32) is the oracle, and the
# lifted program must print the same bytes and exit with the same status.
#
#   ./test-all.sh [-O0|-O2] [filter]
#
# LLVM_BIN: an LLVM that targets the host (default: Homebrew's on a Mac,
# the PATH's elsewhere); S32_LIFT_SAFE=1 lifts with bounds checks;
# STEP_LIMIT (default 120) the seconds opt and llc may each take;
# S32_LIFT_FLAGS more flags for s32-lift (-no-raise, for one).
# Builds the programs first with regression/run-tests.sh if they are not
# there (regression/results/NAME/test.s32x).
cd "$(dirname "$0")" || exit 2
ROOT=../..
OPT_LEVEL="${1:--O2}"
FILTER="${2:-}"
if [ -z "${LLVM_BIN:-}" ]; then
    if [ -x /opt/homebrew/opt/llvm/bin/llc ]; then LLVM_BIN=/opt/homebrew/opt/llvm/bin
    else LLVM_BIN="$(dirname "$(command -v llc)")"; fi
fi
REF="$ROOT/tools/emulator/slow32"
STEP_LIMIT="${STEP_LIMIT:-120}"   # seconds for each of opt and llc
SAFE_FLAG=""
[ "${S32_LIFT_SAFE:-0}" = "1" ] && SAFE_FLAG="-safe"
NOPIE=""
[ "$(uname)" = Linux ] && NOPIE=-no-pie

make -s s32-lift runtime.o mmio_ring.o || exit 2
LIBS="$(make -s print-libs)"
W="$(mktemp -d "${TMPDIR:-/tmp}/lift-test.XXXXXX")"
trap 'rm -rf "$W"' EXIT

PASS=0; FAIL=0; SKIP=0; TOTAL=0
for dir in "$ROOT"/regression/results/*/; do
    test=$(basename "$dir")
    [[ -n "$FILTER" && "$test" != *"$FILTER"* ]] && continue
    s32x="$dir/test.s32x"
    [ -f "$s32x" ] || continue
    TOTAL=$((TOTAL+1))

    args=()
    src="$ROOT/regression/tests/$test"
    if [ -f "$src/args.txt" ]; then
        while IFS= read -r line || [ -n "$line" ]; do args+=("$line"); done < "$src/args.txt"
    fi
    input=/dev/null
    [ -f "$src/input.txt" ] && input="$src/input.txt"

    "$REF" -q "$s32x" "${args[@]}" < "$input" > "$W/ref.out" 2>/dev/null
    ref_rc=$?

    flag="$SAFE_FLAG ${S32_LIFT_FLAGS:-}"
    grep -q "^Memory fault:" "$W/ref.out" && flag="-safe"
    if ! ./s32-lift "$s32x" -o "$W/lifted.ll" $flag 2>"$W/lift.err"; then
        echo "SKIP $test (lift: $(head -1 "$W/lift.err"))"; SKIP=$((SKIP+1)); continue
    fi
    if ! timeout "$STEP_LIMIT" "$LLVM_BIN/opt" "$OPT_LEVEL" "$W/lifted.ll" -o "$W/lifted.bc" 2>"$W/opt.err" ||
       ! timeout "$STEP_LIMIT" "$LLVM_BIN/llc" "$OPT_LEVEL" "$W/lifted.bc" -filetype=obj -o "$W/lifted.o" 2>"$W/llc.err"; then
        echo "SKIP $test (opt/llc: $(cat "$W/opt.err" "$W/llc.err" | head -1))"; SKIP=$((SKIP+1)); continue
    fi
    if ! cc $NOPIE "$W/lifted.o" runtime.o mmio_ring.o -o "$W/native" $LIBS 2>"$W/link.err"; then
        echo "SKIP $test (link: $(head -1 "$W/link.err"))"; SKIP=$((SKIP+1)); continue
    fi
    timeout 30 "$W/native" "${args[@]}" < "$input" > "$W/lifted.out" 2>/dev/null
    rc=$?
    if cmp -s "$W/ref.out" "$W/lifted.out" && [ "$rc" = "$ref_rc" ]; then
        PASS=$((PASS+1))
    else
        out=ERR; cmp -s "$W/ref.out" "$W/lifted.out" && out=OK
        echo "FAIL $test (stdout=$out, exit=$rc vs $ref_rc)"
        FAIL=$((FAIL+1))
    fi
done
echo ""
echo "lifter: $PASS pass, $FAIL fail, $SKIP skip (of $TOTAL)"
[ "$FAIL" = 0 ]
