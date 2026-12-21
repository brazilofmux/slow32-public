#!/bin/bash
# islisp/ gate.
#
#   tests/run-tests.sh            everything below
#   tests/run-tests.sh quick      host build over the suite only
#
# 1. verify (host):    the ISLISP verification suite through out/islisp-host
# 2. verify (s32x):    the same through out/islisp.s32x on the DBT
# 3. stage08 identity: every verify file's output from out/islisp-stage08.s32x
#                      byte-identical to the clang build's (when the stage08
#                      build exists; build.sh stage08 makes it)
# 4. programs:         tests/*.lsp on the emulator, byte-diffed against the
#                      oracle (when the oracle image is present), exit 0 on both
#
# The suite lives in ~/refs/eisl/verify, never in the tree.
set -u
HERE="$(cd "$(dirname "$0")" && pwd)"
IDIR="$(cd "$HERE/.." && pwd)"
ROOT="$(cd "$IDIR/.." && pwd)"
EMU="${EMU:-$ROOT/tools/dbt/slow32-dbt}"
VERIFY="${VERIFY:-$HOME/refs/eisl/verify}"
FAIL=0
PASS=0

[ -x "$IDIR/out/islisp-host" ] && [ -f "$IDIR/out/islisp.s32x" ] || "$IDIR/build.sh" >/dev/null

# A binary older than what it is made of is rebuilt: the sources, and the C
# library it was linked with.  The stage08 build sat here from 2026-10-30,
# two days before the kit's library took musl's libm, and the identity check
# below went on comparing it -- identical on the DBT, whose math is the
# host's, and eleven lines of number.out apart on the interpreters, which
# read as a defect in the kit's libm (2026-11-11) until its date was looked at.
KIT="${KIT:-$HOME/s32x}"
stale() {       # binary, then what it depends on
    local bin="$1"; shift
    [ -f "$bin" ] || return 1
    [ -n "$(find "$IDIR/src" "$@" -newer "$bin" 2>/dev/null | head -1)" ]
}
if stale "$IDIR/out/islisp.s32x" "$ROOT/runtime/libm.s32a" "$ROOT/runtime/libc_mmio.s32a" "$ROOT/runtime/libs32.s32a"; then
    "$IDIR/build.sh" >/dev/null
fi
# A stage08 build that fails is a failure, and leaves no old binary for
# the identity check to compare: one from before <sys/wait.h> came in,
# which stage08's library has not, passed it for a day.
S08_BUILD=ok
if stale "$IDIR/out/islisp-stage08.s32x" "$KIT/selfhost/libm.s32a" "$KIT/selfhost/libc.s32a" "$KIT/cc.s32x"; then
    if ! "$IDIR/build.sh" stage08 >/dev/null; then
        S08_BUILD=failed
        rm -f "$IDIR/out/islisp-stage08.s32x"
    fi
fi

echo "=== verify (host) ==="
if OUT=/tmp/islisp-gate-host "$HERE/run-verify.sh" --host | tail -1 | grep -q " 0 fail"; then PASS=$((PASS+1)); echo "  PASS"; else FAIL=$((FAIL+1)); echo "  FAIL"; fi
[ "${1:-}" = quick ] && { echo "islisp: $PASS passed, $FAIL failed"; exit $FAIL; }

echo "=== verify (SLOW-32, clang build) ==="
if OUT=/tmp/islisp-gate-s32x "$HERE/run-verify.sh" --s32x | tail -1 | grep -q " 0 fail"; then PASS=$((PASS+1)); echo "  PASS"; else FAIL=$((FAIL+1)); echo "  FAIL"; fi

echo "=== stage08 identity ==="
if [ "$S08_BUILD" = failed ]; then
    FAIL=$((FAIL+1)); echo "  FAIL (build.sh stage08 failed)"
elif [ -f "$IDIR/out/islisp-stage08.s32x" ]; then
    OUT=/tmp/islisp-gate-stage08 "$HERE/run-verify.sh" --stage08 >/dev/null 2>&1
    diffs=0
    for f in /tmp/islisp-gate-s32x/ours/*.out; do
        b="$(basename "$f")"
        if ! cmp -s "$f" "/tmp/islisp-gate-stage08/ours/$b"; then diffs=$((diffs+1)); echo "  differs: $b"; fi
    done
    if [ "$diffs" -eq 0 ]; then PASS=$((PASS+1)); echo "  PASS (identical over $(ls /tmp/islisp-gate-s32x/ours | wc -l | tr -d ' ') files)"; else FAIL=$((FAIL+1)); echo "  FAIL ($diffs differ)"; fi
else
    echo "  SKIP (no out/islisp-stage08.s32x; ./build.sh stage08)"
fi

echo "=== programs vs the oracle ==="
ORACLE=1
"$HERE/oracle.sh" --check 2>/dev/null || ORACLE=0
W="$(mktemp -d "$HOME/.islisp-tests.XXXXXX")"
trap 'rm -rf "$W"' EXIT
for f in "$HERE"/*.lsp; do
    [ -e "$f" ] || continue
    b="$(basename "$f" .lsp)"
    cp "$f" "$W/$b.lsp"
    (cd "$W" && "$EMU" "$IDIR/out/islisp.s32x" -l "$IDIR/lib" "$b.lsp" > "$W/$b.got" 2>&1); grc=$?
    if [ "$ORACLE" = 1 ]; then
        (cd "$W" && "$HERE/oracle.sh" "$W/$b.lsp" > "$W/$b.want" 2>&1); wrc=$?
        if [ "$grc" -ne 0 ] || [ "$wrc" -ne 0 ]; then printf "  %-20s FAIL (exit ours=%s oracle=%s)\n" "$b" "$grc" "$wrc"; FAIL=$((FAIL+1))
        elif ! cmp -s "$W/$b.want" "$W/$b.got"; then printf "  %-20s FAIL (output differs)\n" "$b"; diff "$W/$b.want" "$W/$b.got" | head -6; FAIL=$((FAIL+1))
        # <name>.expected is what regression/run-kit-islisp.sh holds the
        # kit's islisp to, where there is no oracle; it must stay the oracle's.
        elif [ -f "$HERE/$b.expected" ] && ! cmp -s "$W/$b.want" "$HERE/$b.expected"; then printf "  %-20s FAIL (%s.expected is not the oracle's output)\n" "$b" "$b"; FAIL=$((FAIL+1))
        else printf "  %-20s PASS\n" "$b"; PASS=$((PASS+1)); fi
    else
        if [ "$grc" -ne 0 ]; then printf "  %-20s FAIL (exit %s)\n" "$b" "$grc"; FAIL=$((FAIL+1))
        elif [ -f "$HERE/$b.expected" ]; then
            if cmp -s "$HERE/$b.expected" "$W/$b.got"; then printf "  %-20s PASS (oracle absent; against %s.expected)\n" "$b" "$b"; PASS=$((PASS+1))
            else printf "  %-20s FAIL (differs from %s.expected)\n" "$b" "$b"; FAIL=$((FAIL+1)); fi
        else printf "  %-20s PASS (exit 0; oracle absent, output not diffed)\n" "$b"; PASS=$((PASS+1)); fi
    fi
done

echo "=== our own cases ==="
# What the oracle cannot judge (our messages, our extensions):
# cases/NAME.lsp, run in a directory of its own with the other
# cases/NAME.* files beside it (NAME.in its standard input, NAME.args
# the words islisp is given after the file), held to
# cases/NAME.expected -- standard output, then standard error, then
# "exit N".
for f in "$HERE"/cases/*.lsp; do
    [ -e "$f" ] || continue
    b="$(basename "$f" .lsp)"
    C="$W/case-$b"; mkdir -p "$C"
    cp "$HERE/cases/$b".* "$C/"
    inp=/dev/null; [ -f "$C/$b.in" ] && inp="$C/$b.in"
    args=(); [ -f "$C/$b.args" ] && read -r -a args < "$C/$b.args"
    (cd "$C" && "$EMU" "$IDIR/out/islisp.s32x" -l "$IDIR/lib" "$b.lsp" ${args[@]+"${args[@]}"} < "$inp" > "$C/out" 2> "$C/err"); rc=$?
    cat "$C/out" "$C/err" > "$C/got"; echo "exit $rc" >> "$C/got"
    if cmp -s "$HERE/cases/$b.expected" "$C/got"; then printf "  %-20s PASS\n" "$b"; PASS=$((PASS+1))
    else printf "  %-20s FAIL\n" "$b"; diff "$HERE/cases/$b.expected" "$C/got" | head -8; FAIL=$((FAIL+1)); fi
done

echo "islisp: $PASS passed, $FAIL failed"
exit $FAIL
