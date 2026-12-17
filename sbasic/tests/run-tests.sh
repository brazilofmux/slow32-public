#!/bin/bash
# Run SLOW BASIC test suite
set -e

BASDIR="$(cd "$(dirname "$0")/.." && pwd)"
EMU="${EMU:-$BASDIR/../tools/emulator/slow32-fast}"
# SBASIC: another build of the interpreter (the slow32:basic image's,
# /opt/slow32/basic/sbasic.s32x), run against these tests
SBASIC="${SBASIC:-$BASDIR/sbasic.s32x}"
FILTER_FAULTS="${FILTER_FAULTS:-1}"
# --update: write each test's output over its .expected (after a change
# whose new output has been checked, e.g. against QBasic with
# tests/nbs.py's oracle); review the git diff before committing
UPDATE=0
if [ "${1:-}" = "--update" ]; then UPDATE=1; fi
STRICT_FAULTS="${STRICT_FAULTS:-0}"

if [ ! -f "$SBASIC" ]; then
    echo "Error: sbasic.s32x not found. Run build.sh first."
    exit 1
fi

PASS=0
FAIL=0
TOTAL=0

# Filter function: remove emulator status lines
filter_output() {
    local grep_args=(
        -e "^Starting execution" \
        -e "^MMIO enabled" \
        -e "^HALT at" \
        -e "^Program halted" \
        -e "^Exit code:" \
        -e "^Instructions executed" \
        -e "^Simulated cycles" \
        -e "^Cycles:" \
        -e "^Wall time:" \
        -e "^Performance:" \
        -e "instructions/second"
    )
    if [ "$FILTER_FAULTS" = "1" ]; then
        grep_args+=(
            -e "^Error: Read out of bounds" \
            -e "^Error: Write out of bounds" \
            -e "^DBT: Memory fault at PC="
        )
    fi
    grep -v "${grep_args[@]}" || true
}

has_fault_signature() {
    grep -Eq "^Error: Read out of bounds|^Error: Write out of bounds|^DBT: Memory fault at PC="
}

for testfile in "$BASDIR"/tests/*.bas; do
    name=$(basename "$testfile" .bas)
    expected="$BASDIR/tests/$name.expected"
    TOTAL=$((TOTAL + 1))

    # Run test: merge stdout+stderr, filter emulator lines
    # (one with a .in is run by name, the .in its keyboard)
    if [ -f "${testfile%.bas}.in" ]; then
        raw_output=$( (cd "$BASDIR" && "$EMU" "$SBASIC" "$testfile") < "${testfile%.bas}.in" 2>&1 ) && status=0 || status=$?
    else
        raw_output=$( (cat "$testfile"; echo "RUN") | (cd "$BASDIR" && "$EMU" "$SBASIC") 2>&1 ) && status=0 || status=$?
    fi
    actual=$( printf '%s\n' "$raw_output" | filter_output )

    # its exit status: 1 when an error stopped it -- its last line says so
    want=0
    if printf '%s\n' "$actual" | tail -1 | grep -Eq "^Error(:| in line )"; then want=1; fi
    if [ "$status" != "$want" ]; then
        echo "  FAIL: $name (exit status $status, not $want)"
        FAIL=$((FAIL + 1))
        continue
    fi

    if [ "$STRICT_FAULTS" = "1" ] && printf '%s\n' "$raw_output" | has_fault_signature; then
        echo "  FAIL: $name (fault signature)"
        printf '%s\n' "$raw_output" | grep -E "^Error: Read out of bounds|^Error: Write out of bounds|^DBT: Memory fault at PC=" | head -1 | sed 's/^/      /'
        FAIL=$((FAIL + 1))
        continue
    fi

    if [ -f "$expected" ] && [ "$UPDATE" = "1" ]; then
        if [ "$actual" != "$(cat "$expected")" ]; then
            printf '%s\n' "$actual" > "$expected"
            echo "  UPDATED: $name"
        fi
    fi

    if [ -f "$expected" ]; then
        exp=$(cat "$expected")
        if [ "$actual" = "$exp" ]; then
            echo "  PASS: $name"
            PASS=$((PASS + 1))
        else
            echo "  FAIL: $name"
            echo "    Expected:"
            echo "$exp" | head -5 | sed 's/^/      /'
            echo "    Got:"
            echo "$actual" | head -5 | sed 's/^/      /'
            FAIL=$((FAIL + 1))
        fi
    else
        # No expected file — just check it doesn't error
        if echo "$actual" | grep -q "^Error"; then
            echo "  FAIL: $name (error in output)"
            echo "$actual" | grep "Error" | head -3 | sed 's/^/      /'
            FAIL=$((FAIL + 1))
        else
            echo "  PASS: $name (no .expected file, no errors)"
            PASS=$((PASS + 1))
        fi
    fi
done

# the graphics statements where there is no tube
TOTAL=$((TOTAL + 1))
actual=$("$EMU" --deny tube "$SBASIC" "$BASDIR/tests/notube/notube.bas" 2>&1 </dev/null | filter_output) || true
if [ "$actual" = "$(cat "$BASDIR/tests/notube/notube.expected")" ]; then
    echo "  PASS: notube"
    PASS=$((PASS + 1))
else
    echo "  FAIL: notube"
    echo "$actual" | head -5 | sed 's/^/      /'
    FAIL=$((FAIL + 1))
fi

echo ""
echo "$PASS/$TOTAL passed, $FAIL failed"
exit $FAIL
