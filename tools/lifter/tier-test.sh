#!/bin/bash
# The function tier (tools/dbt/tier.h, tools/lifter/tier.py) on Lua: a tier
# library for lua/lua.s32x, then Lua's own tests and tests/tier-unwind.lua
# run by the DBT with it and without it, the two required to print the
# same bytes.  The library takes functions that call out, call each other,
# call through pointers, and unwind (errors in metamethods they call, caught
# below, between and above them).  Then SQLite, when sqlite/build.sh has
# built its shell: a library of B-tree and record functions, which call
# out from inside loops, on tests/tier-sqlite.sql.  It is the leg that
# fails when a call out is not handed guest memory and LLVM moves the
# loop's loads past it (checked against tier.py with that undone).  Last,
# a library offered to the wrong program, which the DBT must refuse.
#
# After a change to tier.py, s32-lift, or the DBT's tier, hook stubs or
# dispatch.  arm64 or x86-64, with LLVM's opt, llc and
# llvm-extract (LLVM_BIN, PATH or Homebrew); exit 2 without them.
set -u
unset S32_TIER
export S32_FTIER=off             # the runs without the tier are to be without it (unset is bg)
HERE="$(cd "$(dirname "$0")" && pwd)"
ROOT="$HERE/../.."
DBT="$ROOT/tools/dbt/slow32-dbt"
LUA="$ROOT/lua/lua.s32x"
case "$(uname -m)" in arm64|aarch64|x86_64) ;; *) echo "tier-test: arm64 or x86-64 only"; exit 2;; esac
for t in opt llc llvm-extract; do
    if [ -z "${LLVM_BIN:-}" ] && ! command -v $t >/dev/null && [ ! -x /opt/homebrew/opt/llvm/bin/$t ]; then
        echo "tier-test: no $t (set LLVM_BIN)"; exit 2
    fi
done
[ -x "$DBT" ] && [ -x "$HERE/s32-lift" ] && [ -f "$LUA" ] || { echo "tier-test: build tools/dbt and tools/lifter first"; exit 2; }

W=$(mktemp -d "${TMPDIR:-/tmp}/tier-test.XXXXXX")
trap 'rm -rf "$W"' EXIT
LIB="$W/lua-tier.so"
if ! python3 "$HERE/tier.py" "$LUA" -o "$LIB" \
        lua_geti lua_compare luaV_lessthan lua_seti lua_type lua_settop \
        sort_comp auxsort luaD_precall > "$W/build.log" 2>&1; then
    cat "$W/build.log"; echo "tier-test: FAIL (tier.py)"; exit 1
fi
grep "^tier.py" "$W/build.log"

pass=0 fail=0
for f in "$ROOT"/lua/tests/*.lua "$HERE/tests/tier-unwind.lua"; do
    n=$(basename "$f")
    "$DBT" "$LUA" < "$f" > "$W/plain.out" 2>&1
    S32_TIER="$LIB" "$DBT" -v "$LUA" < "$f" > "$W/tier.out" 2> "$W/tier.err"
    use=$(grep -o "[0-9]* functions, [0-9]* calls out ([0-9]* to native code), [0-9]* unwound" "$W/tier.err")
    if [ -z "$use" ]; then
        echo "FAIL $n: the tier did not load"; grep -i tier "$W/tier.err"; fail=$((fail+1))
    elif cmp -s "$W/plain.out" "$W/tier.out"; then
        echo "ok   $n ($use)"; pass=$((pass+1))
    else
        echo "FAIL $n ($use)"; diff "$W/plain.out" "$W/tier.out" | head -5; fail=$((fail+1))
    fi
done
# the unwinding test must have unwound
if ! S32_TIER="$LIB" "$DBT" -v "$LUA" < "$HERE/tests/tier-unwind.lua" 2>&1 >/dev/null | grep -q " [1-9][0-9]* unwound"; then
    echo "FAIL tier-unwind.lua unwound nothing"; fail=$((fail+1))
fi

# SQLite: calls out inside loops
SQ="$ROOT/sqlite/out/sqlite3.s32x"
if [ -f "$SQ" ]; then
    if python3 "$HERE/tier.py" "$SQ" -o "$W/sq-tier.so" sqlite3BtreeNext sqlite3BtreeTableMoveto \
            sqlite3BtreeIndexMoveto sqlite3VdbeRecordCompareWithSkip vdbeRecordCompareString \
            sqlite3BtreeInsert getCellInfo moveToRoot > "$W/sq-build.log" 2>&1; then
        "$DBT" "$SQ" < "$HERE/tests/tier-sqlite.sql" > "$W/plain.out" 2>&1
        S32_TIER="$W/sq-tier.so" "$DBT" -v "$SQ" < "$HERE/tests/tier-sqlite.sql" > "$W/tier.out" 2> "$W/tier.err"
        use=$(grep -o "[0-9]* functions, [0-9]* calls out ([0-9]* to native code), [0-9]* unwound" "$W/tier.err")
        if [ -n "$use" ] && cmp -s "$W/plain.out" "$W/tier.out"; then
            echo "ok   tier-sqlite.sql ($use)"; pass=$((pass+1))
        else
            echo "FAIL tier-sqlite.sql (${use:-the tier did not load})"; diff "$W/plain.out" "$W/tier.out" | head -5; fail=$((fail+1))
        fi
    else
        cat "$W/sq-build.log"; echo "FAIL tier.py on sqlite3.s32x"; fail=$((fail+1))
    fi
else
    echo "skip tier-sqlite.sql (no sqlite/out/sqlite3.s32x: sqlite/build.sh)"
fi

# callers of what does not keep the calling convention (tools/dbt/tests/
# ftier-conv.s): each refused by name; and those that only call these, taken
CLANG="${CLANG:-$HOME/llvm-project/build/bin/clang}"
CV="$ROOT/tools/dbt/tests/ftier-conv"
if [ -x "$CLANG" ] && SLOW32_HOME="$ROOT" "$CLANG" --target=slow32-unknown-none -O2 "$CV.c" "$CV.s" -o "$W/conv.s32x" \
        > "$W/cc.log" 2>&1; then
    took=""
    for f in usepriv usetail usetail2 useleaves tailpriv paras ans9 keep7 in2 a9 k7 i2 rr15 \
             usefind find_on find_zero find_mid twoans kpast; do
        python3 "$HERE/tier.py" "$W/conv.s32x" -o "$W/no.so" $f 2>&1 | grep -q "$f refused: " || took="$took $f"
    done
    if [ -z "$took" ]; then echo "ok   ftier-conv: loose callees refused"; pass=$((pass+1))
    else echo "FAIL ftier-conv: not refused:$took"; fail=$((fail+1)); fi
    if python3 "$HERE/tier.py" "$W/conv.s32x" -o "$W/conv.so" kpriv ktail ktail2 kleaves kparas kknown ka9 kk7 ki2 kr15 kfind \
            tailcpy taildiv tailmod > "$W/build.log" 2>&1 && "$DBT" "$W/conv.s32x" > "$W/plain.out" 2>&1 &&
            S32_TIER="$W/conv.so" "$DBT" "$W/conv.s32x" > "$W/tier.out" 2>&1 && cmp -s "$W/plain.out" "$W/tier.out"; then
        echo "ok   ftier-conv"; pass=$((pass+1))
    else
        echo "FAIL ftier-conv"; tail -2 "$W/build.log"; fail=$((fail+1))
    fi
    # and of what reads the address it returns to (DBT-43)
    if SLOW32_HOME="$ROOT" "$CLANG" --target=slow32-unknown-none -O2 "$ROOT/tools/dbt/tests/ftier-link.c" -o "$W/link.s32x" \
            > "$W/cc.log" 2>&1; then
        took=""
        for f in here tail there two twotail twospill twoptr; do
            python3 "$HERE/tier.py" "$W/link.s32x" -o "$W/no.so" $f 2>&1 | grep -q "$f refused: .*reads the address it returns to" || took="$took $f"
        done
        python3 "$HERE/tier.py" "$W/link.s32x" -o "$W/no.so" mix > "$W/build.log" 2>&1 || took="$took (mix refused)"
        if [ -z "$took" ]; then echo "ok   ftier-link: refused"; pass=$((pass+1))
        else echo "FAIL ftier-link: not refused:$took"; fail=$((fail+1)); fi
    else
        echo "FAIL ftier-link: did not build"; fail=$((fail+1))
    fi
    # floating point to integer past the range (DBT-45)
    F=""; for f in ws wus wd wud ls lus ld lud; do F="$F v$f kbig$f kneg$f knan$f"; done
    if SLOW32_HOME="$ROOT" "$CLANG" --target=slow32-unknown-none -O2 "$HERE/tests/tier-fcvt.c" -o "$W/fcvt.s32x" > "$W/cc.log" 2>&1 &&
            python3 "$HERE/tier.py" "$W/fcvt.s32x" -o "$W/fcvt.so" $F > "$W/build.log" 2>&1 &&
            "$DBT" "$W/fcvt.s32x" > "$W/plain.out" 2>&1 &&
            S32_TIER="$W/fcvt.so" "$DBT" -v "$W/fcvt.s32x" > "$W/tier.out" 2> "$W/tier.err" &&
            grep -q "tier: 32 functions" "$W/tier.err" && cmp -s "$W/plain.out" "$W/tier.out"; then
        echo "ok   tier-fcvt"; pass=$((pass+1))
    else
        echo "FAIL tier-fcvt"; tail -2 "$W/cc.log" "$W/build.log"; diff "$W/plain.out" "$W/tier.out" | head -4; fail=$((fail+1))
    fi
else
    echo "skip ftier-conv, ftier-link, tier-fcvt (no clang for SLOW-32; set CLANG)"
fi

# another program: refused, and run as without the tier
P2=$(ls "$ROOT"/regression/results/*/test.s32x 2>/dev/null | head -1)
if [ -n "$P2" ]; then
    if S32_TIER="$LIB" "$DBT" "$P2" < /dev/null 2>&1 >/dev/null | grep -q "built for another program"; then
        echo "ok   refused for $(basename "$(dirname "$P2")")"; pass=$((pass+1))
    else
        echo "FAIL a library for lua.s32x was not refused for $P2"; fail=$((fail+1))
    fi
fi
echo "tier-test: $pass ok, $fail failed"
[ $fail -eq 0 ]
