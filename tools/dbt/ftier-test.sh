#!/bin/bash
# The DBT's own function tier (tools/dbt/ftier_a64.c, S32_FTIER): every
# function it takes translated whole, run against the DBT without it.
# Lua's tests and the lifter's tier-unwind.lua, then SQLite on
# tools/lifter/tests/tier-sqlite.sql when sqlite/build.sh has built its
# shell, each required to print the same bytes; then the clang-built
# regression suite and the stage08-built kit corpus through their
# differential harnesses with S32_FTIER=all in the environment, which
# every engine but the DBT ignores.  The kit corpus is the leg that
# fails when a call is made to a function that does not keep the
# calling convention as if it did (the kit's __moddi3 calls a helper
# that answers in r11 and r12).  Last, a C++ program that throws, for
# which the tier must take nothing (the unwinder reads callee-saved
# registers from the register file).
#
# After a change to ftier_a64.c or the DBT's tier, hook stubs or dispatch.
# arm64 only.  ~45 s, the harnesses reusing what they built; FAST=1 skips
# them (~15 s).
set -u
HERE="$(cd "$(dirname "$0")" && pwd)"
ROOT="$HERE/../.."
DBT="$HERE/slow32-dbt"
LUA="$ROOT/lua/lua.s32x"
case "$(uname -m)" in arm64|aarch64) ;; *) echo "ftier-test: arm64 only"; exit 2;; esac
[ -x "$DBT" ] && [ -f "$LUA" ] || { echo "ftier-test: build tools/dbt and lua first"; exit 2; }

W=$(mktemp -d "${TMPDIR:-/tmp}/ftier-test.XXXXXX")
trap 'rm -rf "$W"' EXIT
pass=0 fail=0

# one program on stdin, with the tier and without; $3 is the least the tier must take
same() {
    local n="$1" prog="$2" least="$3" in="$4"
    "$DBT" "$prog" < "$in" > "$W/plain.out" 2>&1
    S32_FTIER=all "$DBT" -v "$prog" < "$in" > "$W/tier.out" 2> "$W/tier.err"
    local use k
    use=$(grep -o "ftier: [0-9]* functions, [0-9]* returns to the blocks partway" "$W/tier.err")
    k=$(echo "$use" | grep -o "[0-9]* functions" | grep -o "[0-9]*")
    if [ -z "$k" ] || [ "$k" -lt "$least" ]; then
        echo "FAIL $n: the tier took ${k:-nothing}"; fail=$((fail+1))
    elif cmp -s "$W/plain.out" "$W/tier.out"; then
        echo "ok   $n (${use#ftier: })"; pass=$((pass+1))
    else
        echo "FAIL $n (${use#ftier: })"; diff "$W/plain.out" "$W/tier.out" | head -5; fail=$((fail+1))
    fi
}

for f in "$ROOT"/lua/tests/*.lua "$ROOT/tools/lifter/tests/tier-unwind.lua"; do
    same "$(basename "$f")" "$LUA" 1000 "$f"
done
SQ="$ROOT/sqlite/out/sqlite3.s32x"
if [ -f "$SQ" ]; then
    same tier-sqlite.sql "$SQ" 2000 "$ROOT/tools/lifter/tests/tier-sqlite.sql"
else
    echo "skip sqlite (run sqlite/build.sh)"
fi

# a program that unwinds: nothing taken, and the same answer
CXX="$ROOT/regression/results/cpp-exceptions/test.s32x"
if [ -f "$CXX" ]; then
    S32_FTIER=all "$DBT" -v "$CXX" < /dev/null > "$W/tier.out" 2> "$W/tier.err"
    if grep -q "ftier: not for a program that unwinds" "$W/tier.err"; then
        echo "ok   refused for cpp-exceptions"; pass=$((pass+1))
    else
        echo "FAIL cpp-exceptions: the tier was not refused"; fail=$((fail+1))
    fi
else
    echo "skip cpp-exceptions (run regression/run-tests.sh)"
fi

if [ -z "${FAST:-}" ]; then
    if (cd "$ROOT/regression" && S32_FTIER=all ./run-differential.sh > "$W/diff.log" 2>&1); then
        echo "ok   run-differential.sh ($(grep -o "[0-9][0-9]* agree" "$W/diff.log" | tail -1))"; pass=$((pass+1))
    else
        echo "FAIL run-differential.sh"; grep -A3 "Divergent" "$W/diff.log"; fail=$((fail+1))
    fi
    if (cd "$ROOT/regression" && S32_FTIER=all ./run-kit-differential.sh > "$W/kit.log" 2>&1); then
        echo "ok   run-kit-differential.sh ($(grep -o "[0-9][0-9]* agree" "$W/kit.log" | tail -1))"; pass=$((pass+1))
    else
        echo "FAIL run-kit-differential.sh"; sed -n '/DIVERGENCES/,$p' "$W/kit.log" | head -8; fail=$((fail+1))
    fi
fi

echo "ftier-test: $pass ok, $fail failed"
[ "$fail" -eq 0 ]
