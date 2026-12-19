#!/bin/bash
# Gerry Jackson's Forth 2012 test suite (github.com/gerryjackson/forth2012-test-suite)
# on the kernel and prelude: runtests.fth (Core, Core extensions, Block,
# Double, Exception, Facility, File, Locals, Memory, Tools, Search order,
# String) and fp/runfptests.fth (Floating-Point, with paranoia).  It is not
# vendored: FORTH2012_SUITE names a clone (default ~/refs/forth/forth2012-
# test-suite); exit 2 without one.  Each run works in a fresh copy of the
# suite's src directory, since the file and block tests write there.
#
# Passes when runtests.fth's report totals 0 errors, every fp file reports
# #ERRORS: 0, paranoia finds no failures, defects or flaws, and no line
# says INCORRECT RESULT, WRONG NUMBER, or "name ?".
#
# fpzero-test.4th uses gforth's F>, which is not a standard word; it is
# defined for the run (as FSWAP F<), not in the prelude.
set -u
cd "$(dirname "$0")/.."
EMU="${EMU:-../tools/emulator/slow32-fast}"
KERNEL="${S32_FORTH_KERNEL:-kernel.s32x}"
PRELUDE="${S32_FORTH_PRELUDE:-prelude.fth}"
SUITE="${FORTH2012_SUITE:-$HOME/refs/forth/forth2012-test-suite}"
if [ ! -f "$SUITE/src/runtests.fth" ]; then
    echo "run-forth2012-suite: no suite at $SUITE (set FORTH2012_SUITE)" >&2
    exit 2
fi
EMU="$(cd "$(dirname "$EMU")" && pwd)/$(basename "$EMU")"
KERNEL="$(pwd)/$KERNEL"
PRELUDE="$(cd "$(dirname "$PRELUDE")" && pwd)/$(basename "$PRELUDE")"
TMP=$(mktemp -d) || exit 1
trap 'rm -rf "$TMP"' EXIT
fail=0

run() {   # run DIR LINES...: the lines as input, in a fresh copy, from DIR
    local dir="$1"; shift
    rm -rf "$TMP/src" && cp -R "$SUITE/src" "$TMP/src"
    (cd "$TMP/src/$dir" && printf '%s\n' "$@" |
        S32_STDIN_PREFIX="$PRELUDE" timeout 600 "$EMU" "$KERNEL" 2>&1)
}

bad_lines() {
    grep -E 'INCORRECT RESULT|WRONG NUMBER| \?$|fault|^Error' || true
}

out=$(run . 'S" runtests.fth" INCLUDED')
total=$(printf '%s\n' "$out" | awk '/^Total/ {print $2}' | tail -1)
bad=$(printf '%s\n' "$out" | bad_lines)
if [ "$total" = 0 ] && [ -z "$bad" ]; then
    echo "runtests.fth    ok   (every word set, 0 errors)"
else
    echo "runtests.fth    FAIL (total ${total:-none})"
    printf '%s\n' "$out" | bad_lines | head -12 | sed 's/^/    /'
    fail=1
fi

out=$(run fp ': F> FSWAP F< ;' 'S" runfptests.fth" INCLUDED')
files=$(printf '%s\n' "$out" | grep -c '^#ERRORS: 0')
paranoia=$(printf '%s\n' "$out" | grep -c 'No failures, defects nor flaws have been discovered')
ended=$(printf '%s\n' "$out" | grep -c 'FP tests finished')
bad=$(printf '%s\n' "$out" | bad_lines)
if [ "$files" = 5 ] && [ "$paranoia" = 1 ] && [ "$ended" = 1 ] && [ -z "$bad" ]; then
    echo "runfptests.fth  ok   (five files 0 errors, paranoia clean)"
else
    echo "runfptests.fth  FAIL (#ERRORS: 0 in $files of 5, paranoia $paranoia, ended $ended)"
    printf '%s\n' "$out" | bad_lines | head -12 | sed 's/^/    /'
    fail=1
fi
exit $fail
