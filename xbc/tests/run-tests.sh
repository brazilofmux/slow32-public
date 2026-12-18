#!/bin/bash
set -euo pipefail

CLIP_DIR="$(cd "$(dirname "$0")/.." && pwd)"
ROOT="$(dirname "$CLIP_DIR")"
EMU="${EMU:-$ROOT/tools/emulator/slow32-fast}"

echo "Building s32-xbc..."
(cd "$CLIP_DIR" && bash build.sh)

run_one() {   # run_one NAME [RUNDIR [MORE.prg ...]]: MORE named on the command line too
    local name="$1"
    local rundir="${2:-$CLIP_DIR/out}"
    local more=() f
    shift; [ $# -gt 0 ] && shift
    for f in "$@"; do more+=("$CLIP_DIR/tests/$f"); done
    echo "=== $name ==="
    rm -f "$CLIP_DIR/out/${name}.s32x"   # never the last build's program
    if ! bash "$CLIP_DIR/compile-prg.sh" "$CLIP_DIR/tests/${name}.prg" "$CLIP_DIR/out/${name}.s32x" ${more[@]+"${more[@]}"}; then
        echo "  FAIL $name (does not compile)"
        return 1
    fi
    (cd "$rundir" && "$EMU" -q "$CLIP_DIR/out/${name}.s32x") \
        > "$CLIP_DIR/out/${name}.out" 2>"$CLIP_DIR/out/${name}.err" || true
    if diff -u "$CLIP_DIR/tests/${name}.expected" "$CLIP_DIR/out/${name}.out"; then
        echo "  OK  $name"
        return 0
    fi
    echo "  FAIL $name"
    echo "--- stderr ---"
    cat "$CLIP_DIR/out/${name}.err"
    return 1
}

fail=0
run_one hello || fail=1
run_one loop || fail=1
run_one case || fail=1
run_one hybrid || fail=1
run_one libskip || fail=1
run_one dofile "$CLIP_DIR/tests" || fail=1
run_one doproc || fail=1
run_one privall || fail=1
run_one maclocal || fail=1
run_one pubclip || fail=1
run_one numops || fail=1
run_one scopes || fail=1
run_one recurse || fail=1
run_one tables || fail=1
run_one records || fail=1
run_one indexes || fail=1
run_one orders || fail=1
run_one files || fail=1
run_one functions12 || fail=1
run_one setproc || fail=1
run_one listed "$CLIP_DIR/out" listlib.prg listsub.prg || fail=1
run_one dosend "$CLIP_DIR/tests" || fail=1
run_one scanidx "$CLIP_DIR/out" || fail=1
run_one sortkeys "$CLIP_DIR/out" || fail=1
run_one eqkeys "$CLIP_DIR/out" || fail=1
run_one dupspan "$CLIP_DIR/out" || fail=1
run_one ndxkeep "$CLIP_DIR/out" || fail=1
run_one mvscope "$CLIP_DIR/out" || fail=1
run_one macrocmd "$CLIP_DIR/out" || fail=1
run_one func || fail=1
run_one funcpriv || fail=1
run_one funclocal || fail=1
run_one ifnum || fail=1
run_one funccase || fail=1
run_one money || fail=1
run_one utf8mode || fail=1
run_one negzero || fail=1
run_one longlit || fail=1
run_one talk "$CLIP_DIR/out" || fail=1
run_one textalt || fail=1

run_one onerror || fail=1
run_one sets || fail=1
run_one limits || fail=1

# What Clipper's compiler refuses, refused at compile time with its
# number: text an expression leaves (C2001), a word that is no command
# (C2005), a string the line ends inside (C2007)
echo "=== compile errors ==="
cedir=$(mktemp -d "$CLIP_DIR/out/ce.XXXXXX")
for c in 'C2001|x := 1 +' 'C2001|? 1 2' 'C2001|? (1 + 2' 'C2005|FOO BAR' 'C2007|? "abc'; do
    want=${c%%|*}
    printf '? "a"\n%s\n? "b"\n' "${c#*|}" > "$cedir/ce.prg"
    if msg=$(bash "$CLIP_DIR/compile-prg.sh" "$cedir/ce.prg" "$cedir/ce.s32x" 2>&1); then
        echo "  FAIL compile errors: ${c#*|} compiled"; fail=1
    elif ! echo "$msg" | grep -q "ce.prg:2: error $want"; then
        echo "  FAIL compile errors: ${c#*|} not $want: $msg"; fail=1
    fi
done
rm -rf "${cedir:?}"
[ "$fail" = 0 ] && echo "  OK  compile errors"

# The default handler with no key to come: the terminal service on, input
# closed.  It must quit (status 1), not wait (the timeout's 124).
echo "=== errquit ==="
rm -f "$CLIP_DIR/out/errquit.s32x"
if bash "$CLIP_DIR/compile-prg.sh" "$CLIP_DIR/tests/errquit.prg" "$CLIP_DIR/out/errquit.s32x" >/dev/null; then
    rc=0
    (cd "$CLIP_DIR/out" && timeout 30 "$EMU" -q "$CLIP_DIR/out/errquit.s32x" </dev/null >/dev/null 2>&1) || rc=$?
    if [ "$rc" -eq 1 ]; then echo "  OK  errquit"; else echo "  FAIL errquit (status $rc)"; fail=1; fi
else
    echo "  FAIL errquit (does not compile)"; fail=1
fi

# The main program's arguments: PCOUNT() counts them, and ERRORLEVEL(4)
# is the exit status
echo "=== mainargs ==="
rm -f "$CLIP_DIR/out/mainargs.s32x"
if bash "$CLIP_DIR/compile-prg.sh" "$CLIP_DIR/tests/mainargs.prg" "$CLIP_DIR/out/mainargs.s32x" >/dev/null; then
    rc=0
    got=$(cd "$CLIP_DIR/out" && "$EMU" -q "$CLIP_DIR/out/mainargs.s32x" one two </dev/null 2>&1) || rc=$?
    want=$(printf '\n         2 one two NIL')
    if [ "$got" = "$want" ] && [ "$rc" -eq 4 ]; then echo "  OK  mainargs"; else echo "  FAIL mainargs (status $rc: $got)"; fail=1; fi
else
    echo "  FAIL mainargs (does not compile)"; fail=1
fi

# The screen a program leaves, keys typed: NAME.prg run on the terminal
# with KEYS (none: no keys), its last screen as xbase/tests/screen.py
# renders it, held to SCREEN -- where the compiled program is Clipper's
# and not dBASE III's (the interpreter's are xbase/tests/screen)
run_screen() {   # run_screen NAME KEYS SCREEN
    local name="$1" keys="$2" want="$3"
    echo "=== $name ($want) ==="
    rm -f "$CLIP_DIR/out/${name}.s32x"
    if ! bash "$CLIP_DIR/compile-prg.sh" "$CLIP_DIR/tests/${name}.prg" "$CLIP_DIR/out/${name}.s32x"; then
        echo "  FAIL $name (does not compile)"
        return 1
    fi
    (cd "$CLIP_DIR/out" && if [ -n "$keys" ]; then cat "$CLIP_DIR/tests/$keys"; fi |
        timeout 20 "$EMU" -q "$CLIP_DIR/out/${name}.s32x") > "$CLIP_DIR/out/${want}.raw" 2>&1 || true
    python3 "$ROOT/xbase/tests/screen.py" "$CLIP_DIR/out/${want}.raw" > "$CLIP_DIR/out/${want}"
    if diff -u "$CLIP_DIR/tests/${want}" "$CLIP_DIR/out/${want}"; then
        echo "  OK  $want"
        return 0
    fi
    echo "  FAIL $want"
    return 1
}
run_screen scrsay "" scrsay.screen || fail=1
run_screen scrqout "" scrqout.screen || fail=1
run_screen scrread scrread1.keys scrread1.screen || fail=1
run_screen scrread scrread2.keys scrread2.screen || fail=1
run_screen scrread scrread3.keys scrread3.screen || fail=1
run_screen scrfmt scrfmt.keys scrfmt.screen || fail=1

echo "=== host emission (LOCAL vs PRIVATE) ==="
bash "$CLIP_DIR/tests/run-host-local.sh" || fail=1

if [ "$fail" -ne 0 ]; then
    echo "=== TESTS FAILED ==="
    exit 1
fi
echo "=== All xbc tests passed ==="
