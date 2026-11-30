#!/bin/bash
# run-tests.sh [--update] [NAME ...] -- every tests/*/NAME.pas through p7,
# run on the DBT (ENGINE= to choose another), its output held to NAME.exp.
#
# --update writes NAME.exp from Free Pascal's build (fpc -Miso) of the same
# program, where FPC can build it.  Where it cannot (FPC 3.2.2 gets label 0,
# comments closed by the other closer, and gotos into the main program
# wrong; docs/plans/pascal.md), NAME.exp is checked by hand, and --update
# leaves it alone -- writing p7's output only if there is none, and saying
# so.  So does a test whose source says "hand-checked": one FPC builds but
# gets wrong.  A test that must not compile has a NAME.err holding the message.
# A NAME.seg is a segment (an E+ extension) linked with NAME.pas.
set -uo pipefail
T="$(cd "$(dirname "$0")" && pwd)"
P="$(dirname "$T")"
ROOT="$(dirname "$P")"
ENGINE="${ENGINE:-$ROOT/tools/dbt/slow32-dbt}"
UPDATE=0
if [ "${1:-}" = --update ]; then UPDATE=1; shift; fi
bash "$P/build.sh" || exit 1
# The S/370 port feeds these sources through 80-column card images whose
# columns 73-80 are sequence numbers: no line passes column 72.
long="$(awk 'length($0) > 72 { print FILENAME ":" FNR }' "$T"/*/*.pas \
    $(ls "$T"/*/*.seg 2>/dev/null))"
if [ -n "$long" ]; then
    echo "run-tests.sh: test lines past column 72:"; echo "$long"; exit 1
fi
# P7=: the compiler under test (default the host build; a .s32x runs on the DBT)
P7="${P7:-$P/out/p7}"
runp7() {
    case "$P7" in
        *.s32x) "$ROOT/tools/dbt/slow32-dbt" "$P7" "$@" ;;
        *) "$P7" "$@" ;;
    esac
}
WORK="$(mktemp -d "${TMPDIR:-/tmp}/p7t.XXXXXX")"
trap 'rm -rf "${WORK:?}"' EXIT
pass=0; fail=0
for src in "$T"/*/*.pas; do
    n="$(basename "${src%.pas}")"
    if [ $# -gt 0 ]; then
        hit=0; for a in "$@"; do [ "$a" = "$n" ] && hit=1; done
        [ $hit = 1 ] || continue
    fi
    d="$(dirname "$src")"
    if [ -f "$d/$n.err" ]; then
        runp7 "$src" "$WORK/$n.s" > "$WORK/$n.msg" 2>&1
        if grep -qF -- "$(cat "$d/$n.err")" "$WORK/$n.msg" &&
           [ "$(tail -1 "$WORK/$n.s")" != "# p7: 0 errors" ]; then
            pass=$((pass + 1))
        else
            echo "FAIL $n: wanted the message: $(cat "$d/$n.err")"; cat "$WORK/$n.msg"
            fail=$((fail + 1))
        fi
        continue
    fi
    seg=(); [ -f "$d/$n.seg" ] && seg=("$d/$n.seg")
    if ! P7="$P7" "$P/compile.sh" "$src" "$WORK/$n.s32x" ${seg[@]+"${seg[@]}"} \
         > "$WORK/$n.msg" 2>&1; then
        echo "FAIL $n: does not compile"; cat "$WORK/$n.msg"
        fail=$((fail + 1)); continue
    fi
    inp=/dev/null; [ -f "$d/$n.inp" ] && inp="$d/$n.inp"
    # in $WORK, where a file a test names (reset(f, name)) is made
    (cd "$WORK" && "$ENGINE" "$WORK/$n.s32x") < "$inp" > "$WORK/$n.out" 2>/dev/null
    echo "exit $?" >> "$WORK/$n.out"
    if [ $UPDATE = 1 ]; then
        mkdir -p "$WORK/fpc"
        cp "$src" "$WORK/fpc/"
        if ! grep -q 'hand-checked' "$src" &&
           (cd "$WORK/fpc" && fpc -Miso "$n.pas" > /dev/null 2>&1); then
            "$WORK/fpc/$n" < "$inp" > "$WORK/$n.fpc" 2>/dev/null
            echo "exit $?" >> "$WORK/$n.fpc"
            cp "$WORK/$n.fpc" "$d/$n.exp"
        elif [ ! -f "$d/$n.exp" ]; then
            cp "$WORK/$n.out" "$d/$n.exp"
            echo "NOTE $n: FPC cannot build it; $n.exp is p7's output -- CHECK IT BY HAND"
        fi
    fi
    if [ -f "$d/$n.exp" ] && cmp -s "$WORK/$n.out" "$d/$n.exp"; then
        pass=$((pass + 1))
    else
        echo "FAIL $n"; diff "$WORK/$n.out" "$d/$n.exp" 2>&1 | head -20
        fail=$((fail + 1))
    fi
done
echo "p7 tests: $pass passed, $fail failed"
[ $fail = 0 ]
