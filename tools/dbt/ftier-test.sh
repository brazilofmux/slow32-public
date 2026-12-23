#!/bin/bash
# The DBT's own function tier (tools/dbt/ftier.c, S32_FTIER): every
# function it takes translated whole, run against the DBT without it.
# Lua's tests and the lifter's tier-unwind.lua, then SQLite on
# tools/lifter/tests/tier-sqlite.sql when sqlite/build.sh has built its
# shell, each required to print the same bytes; then the clang-built
# regression suite and the stage08-built kit corpus through their
# differential harnesses with S32_FTIER=all in the environment, which
# every engine but the DBT ignores.  Then the same with S32_FTIER=jit and
# a low count, and S32_FTIER=bg (Lua, SQLite, both differentials).  The kit corpus is the leg that
# fails when a call is made to a function that does not keep the
# calling convention as if it did (the kit's __moddi3 calls a helper
# that answers in r11 and r12).  Last, a C++ program that throws, for
# which the tier must take nothing (the unwinder reads callee-saved
# registers from the register file).  With a clang for SLOW-32 (CLANG,
# or ~/llvm-project/build/bin/clang), tests/ftier-fault.c: loads past
# memory, one straddling its top, and stores below the W^X limit, from
# functions of the tier, must report the fault the DBT does without it;
# and tests/ftier-known.c, the 64-bit divisions and memory routines the
# tier does itself, must print what the DBT prints without it; so must
# tests/ftier-stack.c, longjmps past the tier, collectors that scan the
# stack and coroutines; tests/ftier-conv.c, functions that do not keep the
# calling convention; tests/ftier-link.c, functions that read the address
# they return to; tests/ftier-out.c, calls out from hot loops to functions
# that longjmp to themselves and past their callers; tests/ftier-tail.c, a jump to a function translated
# later, which must also reach it, and a loop in main, which must be
# entered; tests/ftier-count.sh, counters that run out inside a loop; and tests/ftier-big.sh, a function out of reach.
# The Forth kernel, assembly in no convention of C's, must pass its tests.
# And random functions, from regression/fuzz/tierfuzz.py.
# Every run has a time limit: a hang is a failure.
#
# After a change to ftier.c, ftier_a64.c, ftier_x64.c or the DBT's tier, hook stubs
# or dispatch.  arm64, or x86-64, where jit and bg are not yet and their legs are
# left out.  ~2 min, the harnesses reusing what they built; FAST=1 skips
# them (~30 s).
set -u
unset S32_FTIER S32_TIER         # the runs without the tier are to be without it
HERE="$(cd "$(dirname "$0")" && pwd)"
ROOT="$HERE/../.."
DBT="$HERE/slow32-dbt"
LUA="$ROOT/lua/lua.s32x"
case "$(uname -m)" in
arm64|aarch64) JIT=1;;
x86_64) JIT=; echo "ftier-test: x86-64: S32_FTIER=all alone; the legs for jit and bg are left out";;
*) echo "ftier-test: arm64 or x86-64 only"; exit 2;;
esac
# of the modes named, those this host has
modes() {       # (a case: macOS's bash 3.2 has no @(...) in [[ ]] without extglob)
    local m
    for m in "$@"; do
        case "$JIT:$m" in :jit*|:bg*) ;; *) echo "$m";; esac
    done
}
[ -x "$DBT" ] && [ -f "$LUA" ] || { echo "ftier-test: build tools/dbt and lua first"; exit 2; }

W=$(mktemp -d "${TMPDIR:-/tmp}/ftier-test.XXXXXX")
trap 'rm -rf "$W"' EXIT
pass=0 fail=0 took=0
TO=$(command -v timeout || command -v gtimeout || true)
lim() { local t="$1"; shift; if [ -n "$TO" ]; then "$TO" "$t" "$@"; else "$@"; fi; }

# one program on stdin, with the tier and without; $3 is the least the tier
# must take; MODE is all, or jit:N
same() {
    local n="$1" prog="$2" least="$3" in="$4"
    lim 120 "$DBT" "$prog" < "$in" > "$W/plain.out" 2>&1
    lim 120 env S32_FTIER="${MODE:-all}" "$DBT" -v "$prog" < "$in" > "$W/tier.out" 2> "$W/tier.err"
    local use k
    use=$(grep -o "ftier: [0-9]* functions, [0-9]* returns to the blocks partway" "$W/tier.err")
    k=$(echo "$use" | grep -o "[0-9]* functions" | grep -o "[0-9]*")
    [ -z "$k" ] && [[ "${MODE:-all}" = bg* ]] && grep -q "ftier: [0-9]* waves" "$W/tier.err" && k=0    # none ready in time
    took=$((took + ${k:-0}))
    local osr
    osr=$(grep -o "[0-9]* entries at loop heads" "$W/tier.err" | grep -o "^[0-9]*")
    if [ -z "$k" ] || [ "$k" -lt "$least" ]; then
        echo "FAIL $n: the tier took ${k:-nothing}"; fail=$((fail+1))
    elif [[ "${MODE:-all}" = jit* ]] && [ "${osr:-0}" -lt 1 ]; then
        echo "FAIL $n: no activation went on in the tier at a loop head"; fail=$((fail+1))
    elif cmp -s "$W/plain.out" "$W/tier.out"; then
        echo "ok   $n (${use#ftier: }${osr:+, $osr at loop heads})"; pass=$((pass+1))
    else
        echo "FAIL $n (${use#ftier: })"; diff "$W/plain.out" "$W/tier.out" | head -5; fail=$((fail+1))
    fi
}

for f in "$ROOT"/lua/tests/*.lua "$ROOT/tools/lifter/tests/tier-unwind.lua" "$HERE/tests/ftier-calls.lua"; do
    same "$(basename "$f")" "$LUA" 1000 "$f"
done
SQ="$ROOT/sqlite/out/sqlite3.s32x"
if [ -f "$SQ" ]; then
    same tier-sqlite.sql "$SQ" 2000 "$ROOT/tools/lifter/tests/tier-sqlite.sql"
else
    echo "skip sqlite (run sqlite/build.sh)"
fi
if [ -n "$JIT" ]; then
# translating what turns hot (S32_FTIER=jit), with a low count so that
# waves come early and often: counters in the blocks, entry blocks patched
# while the program runs, calls to functions a later wave translates, and
# activations the blocks were running going on in the tier at a loop head
for f in "$ROOT"/lua/tests/*.lua "$HERE/tests/ftier-calls.lua"; do
    MODE=jit:20 same "$(basename "$f") jit" "$LUA" 10 "$f"
done
# the same, a second thread translating while the blocks run on.  How much
# it has ready before a program ends is not the same twice, and for a short
# one may be nothing: what is asked is that it took something in all
took=0
for f in "$ROOT"/lua/tests/*.lua "$HERE/tests/ftier-calls.lua"; do
    MODE=bg:20 same "$(basename "$f") bg" "$LUA" 0 "$f"
done
if [ "$took" -ge 100 ]; then echo "ok   bg took $took functions"; pass=$((pass+1))
else echo "FAIL bg took $took functions in all of Lua's tests"; fail=$((fail+1)); fi
[ -f "$SQ" ] && MODE=bg:20 same "tier-sqlite.sql bg" "$SQ" 1 "$ROOT/tools/lifter/tests/tier-sqlite.sql"
[ -f "$SQ" ] && MODE=jit:20 same "tier-sqlite.sql jit" "$SQ" 50 "$ROOT/tools/lifter/tests/tier-sqlite.sql"
fi

# a program that unwinds: nothing taken, and the same answer
CXX="$ROOT/regression/results/cpp-exceptions/test.s32x"
if [ -f "$CXX" ]; then
    lim 60 env S32_FTIER=all "$DBT" -v "$CXX" < /dev/null > "$W/tier.out" 2> "$W/tier.err"
    if grep -q "not for this program: it unwinds" "$W/tier.err"; then
        echo "ok   refused for cpp-exceptions"; pass=$((pass+1))
    else
        echo "FAIL cpp-exceptions: the tier was not refused"; fail=$((fail+1))
    fi
else
    echo "skip cpp-exceptions (run regression/run-tests.sh)"
fi

# faults past memory and below the W^X limit
CLANG="${CLANG:-$HOME/llvm-project/build/bin/clang}"
if [ -x "$CLANG" ]; then
    for c in "'r' 0x0FFFFFFE" "'r' 0x10000000" "'r' 0xFFFFFFFC" "'b' 0x10000000" \
             "'w' 0x10" "'w' 0xFFFFFFF0" "'r' 0x0FFFFFFC"; do
        set -- $c
        if ! SLOW32_HOME="$ROOT" "$CLANG" --target=slow32-unknown-none -O2 -DOP="$1" -DADDR="$2" \
                "$HERE/tests/ftier-fault.c" -o "$W/f.s32x" > "$W/cc.log" 2>&1; then
            echo "FAIL ftier-fault $c: did not build"; fail=$((fail+1)); continue
        fi
        a=$(lim 60 "$DBT" "$W/f.s32x" 2>&1)
        b=$(lim 60 env S32_FTIER=rd,rdb,wr "$DBT" "$W/f.s32x" 2>&1)
        if [ "$a" = "$b" ]; then
            echo "ok   ftier-fault $c ($(echo "$a" | tail -1))"; pass=$((pass+1))
        else
            echo "FAIL ftier-fault $c"; echo "  without: $a"; echo "  with:    $b"; fail=$((fail+1))
        fi
    done
    # the routines the tier does itself: the 64-bit divisions, the memory routines
    if SLOW32_HOME="$ROOT" "$CLANG" --target=slow32-unknown-none -O2 "$HERE/tests/ftier-known.c" \
            -o "$W/k.s32x" > "$W/cc.log" 2>&1; then
        a=$(lim 60 "$DBT" "$W/k.s32x" 2>&1)
        for m in $(modes all jit:1); do
            b=$(lim 60 env S32_FTIER=$m "$DBT" "$W/k.s32x" 2>&1)
            if [ "$a" = "$b" ]; then
                echo "ok   ftier-known, $m"; pass=$((pass+1))
            else
                echo "FAIL ftier-known, $m"; diff <(echo "$a") <(echo "$b") | head -6; fail=$((fail+1))
            fi
        done
    else
        echo "FAIL ftier-known: did not build"; fail=$((fail+1))
    fi
    # what a program does with its stack; and a function out of a branch's reach
    against() {     # name, program, "ran" (it must not fault) or "faults"
        local a b m
        a=$(lim 60 "$DBT" "$2" 2>&1)
        case "$3$a" in ran*fault*|ran) echo "FAIL $1: not without the tier either"; fail=$((fail+1)); return;; esac
        # jit:1 never runs out inside a loop already going round (DBT-39)
        for m in $(modes all jit:1 jit:5 jit:20 bg:1 bg:5); do
            b=$(lim 60 env S32_FTIER=$m "$DBT" "$2" 2>&1)
            if [ -n "$a" ] && [ "$a" = "$b" ]; then
                echo "ok   $1, $m"; pass=$((pass+1))
            else
                echo "FAIL $1, $m"; diff <(echo "$a") <(echo "$b") | head -6; fail=$((fail+1))
            fi
        done
    }
    for c in 1 2 3 4 5; do
        if SLOW32_HOME="$ROOT" "$CLANG" --target=slow32-unknown-none -O2 -DCASE=$c -Wl,--stack-size,32M \
                "$HERE/tests/ftier-stack.c" -o "$W/st$c.s32x" > "$W/cc.log" 2>&1; then
            against "ftier-stack $c" "$W/st$c.s32x" ran
        else
            echo "FAIL ftier-stack $c: did not build"; fail=$((fail+1))
        fi
    done
    if SLOW32_HOME="$ROOT" "$CLANG" --target=slow32-unknown-none -O2 "$HERE/tests/ftier-link.c" -o "$W/link.s32x" \
            > "$W/cc.log" 2>&1; then
        against ftier-link "$W/link.s32x" ran
    else
        echo "FAIL ftier-link: did not build"; fail=$((fail+1))
    fi
    if SLOW32_HOME="$ROOT" "$CLANG" --target=slow32-unknown-none -O2 "$HERE/tests/ftier-out.c" -o "$W/out.s32x" \
            > "$W/cc.log" 2>&1; then
        against ftier-out "$W/out.s32x" ran
        lim 60 env S32_FTIER=$([ -n "$JIT" ] && echo jit || echo all) "$DBT" -v "$W/out.s32x" > "$W/out.log" 2>&1
        n=$(sed -n 's/^DBT: tier: .* functions, \([0-9]*\) calls out.*/\1/p' "$W/out.log")
        if [ "${n:-0}" -gt 500000 ]; then echo "ok   ftier-out, jit: $n calls out"; pass=$((pass+1))
        else echo "FAIL ftier-out, jit: ${n:-no} calls out: the tier did not take it"; fail=$((fail+1)); fi
    else
        echo "FAIL ftier-out: did not build"; fail=$((fail+1))
    fi
    if SLOW32_HOME="$ROOT" "$CLANG" --target=slow32-unknown-none -O2 "$HERE/tests/ftier-conv.c" "$HERE/tests/ftier-conv.s" \
            -o "$W/conv.s32x" > "$W/cc.log" 2>&1; then
        against ftier-conv "$W/conv.s32x" ran
    else
        echo "FAIL ftier-conv: did not build"; fail=$((fail+1))
    fi
    if SLOW32_HOME="$ROOT" "$CLANG" --target=slow32-unknown-none -O2 "$HERE/tests/ftier-tail.c" -o "$W/tail.s32x" \
            > "$W/cc.log" 2>&1; then
        against ftier-tail "$W/tail.s32x" ran
        if [ -n "$JIT" ]; then
        lim 60 env S32_FTIER=jit "$DBT" -v "$W/tail.s32x" > "$W/tail.log" 2>&1
        n=$(sed -n 's/.*partway (\([0-9]*\) in calls out).*/\1/p' "$W/tail.log")
        if [ "${n:-9999999}" -lt 100000 ]; then echo "ok   ftier-tail, jit: the jump goes to the later wave's code"; pass=$((pass+1))
        else echo "FAIL ftier-tail, jit: ${n:-no count of} returns to the blocks"; fail=$((fail+1)); fi
        if grep -q " [1-9][0-9]* entries at loop heads" "$W/tail.log"; then echo "ok   ftier-tail, jit: main enters at its loop"; pass=$((pass+1))
        else echo "FAIL ftier-tail, jit: main never entered at its loop"; fail=$((fail+1)); fi
        fi
    else
        echo "FAIL ftier-tail: did not build"; fail=$((fail+1))
    fi
    "$HERE/tests/ftier-count.sh" "$W/count"
    if SLOW32_HOME="$ROOT" "$CLANG" --target=slow32-unknown-none -O2 "$W/count.c" "$W/count.s" \
            -o "$W/count.s32x" > "$W/cc.log" 2>&1; then
        against ftier-count "$W/count.s32x" ran
    else
        echo "FAIL ftier-count: did not build"; fail=$((fail+1))
    fi
    "$HERE/tests/ftier-big.sh" "$W/big"
    if SLOW32_HOME="$ROOT" "$CLANG" --target=slow32-unknown-none -O2 "$W/big.c" "$W/big.s" -o "$W/bigp.s32x" \
            > "$W/cc.log" 2>&1; then
        against ftier-big "$W/bigp.s32x" faults
        # out of an arm64 branch's reach; an x86-64 one's is 2 GB
        if [ "$(uname -m)" = x86_64 ]; then :
        elif lim 60 env S32_FTIER=all "$DBT" -v "$W/bigp.s32x" 2>&1 | grep -q "ftier: big left out: too large"; then
            echo "ok   ftier-big left out"; pass=$((pass+1))
        else
            echo "FAIL ftier-big was not left out"; fail=$((fail+1))
        fi
    else
        echo "FAIL ftier-big: did not build"; fail=$((fail+1))
    fi
else
    echo "skip ftier-fault, ftier-known, ftier-stack, ftier-link, ftier-out, ftier-conv, ftier-tail, ftier-count, ftier-big (no clang for SLOW-32; set CLANG)"
fi

# threaded code, whose every label is a symbol: the Forth kernel (DBT-42)
for m in $(modes all jit:1 jit:5 jit:100 jit bg:1 bg); do
    if out=$(S32_FTIER=$m EMU="$DBT" lim 300 "$ROOT/forth/tests/run-tests.sh" 2>&1); then
        echo "ok   forth/tests, $m"; pass=$((pass+1))
    else
        echo "FAIL forth/tests, $m"; echo "$out" | grep -a FAIL | head -4; fail=$((fail+1))
    fi
done

# random functions, full of clang's selects: regression/fuzz/tierfuzz.py
if out=$(lim 300 env SLOW32_DBT="$DBT" python3 "$ROOT/regression/fuzz/tierfuzz.py" run -n 300 --modes $(modes none all jit:1 jit:5 bg:5 | paste -sd, -) 2>&1); then
    echo "ok   $(echo "$out" | tail -1)"; pass=$((pass+1))
else
    echo "FAIL tierfuzz.py"; echo "$out" | tail -6; fail=$((fail+1))
fi

# a harness of regression/ under a mode of the tier.  kit-tools: the
# compiler, assembler and linker on their own sources, large programs that
# translate a routine long before its callers (DBT-38)
harness() {     # mode, script
    if (cd "$ROOT/regression" && lim 1800 env S32_FTIER="$1" WORK="$W/kt" "./$2" > "$W/h.log" 2>&1); then
        echo "ok   $2, $1 ($(grep -o "[0-9][0-9]* agree" "$W/h.log" | tail -1))"; pass=$((pass+1))
    else
        echo "FAIL $2, $1"; sed -n '/[Dd]ivergent/,$p;/DIVERGENCES/,$p' "$W/h.log" | head -8; tail -3 "$W/h.log"; fail=$((fail+1))
    fi
}
if [ -z "${FAST:-}" ]; then
    for m in $(modes all jit:5 bg:5); do
        harness $m run-differential.sh
        harness $m run-kit-differential.sh
    done
    for m in $(modes jit:5 bg:5) ${JIT:-all}; do
        [ "$m" = 1 ] || harness $m run-kit-tools-differential.sh
    done
fi

echo "ftier-test: $pass ok, $fail failed"
[ "$fail" -eq 0 ]
