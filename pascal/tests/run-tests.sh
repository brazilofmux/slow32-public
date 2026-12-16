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
# A NAME.rte holds the run-time error's line on standard error.
# A NAME.seg is a segment (an E+ extension) linked with NAME.pas.
#
# tests/tp and tests/tperr are Turbo Pascal (docs/plans/turbo.md): p7 is
# told so by a {$MODE TURBO} put before the first line (TP itself refuses
# the directive), and --update takes NAME.exp from Turbo Pascal 5.5 under
# dos-monster (DM=, default ~/x86/dos-monster; TP55=, default
# ~/x86/disks/tp55).  A run-time error's address (TP) or line (p7) is not
# compared.  A Turbo test's units are in tests/tp/units, as NAME.pas;
# compile.sh finds them for p7, and TP builds them with /M.  tests/tp7 holds
# Borland Pascal 7's additions, of which no free original exists: their
# expected output is FPC's -Mtp build (units from tests/tp7/units).  A Turbo test
# that uses Crt is held to TP's screen (dos-monster -D), and p7's output
# is played onto one (ansiscreen.py) to be compared.
set -uo pipefail
T="$(cd "$(dirname "$0")" && pwd)"
P="$(dirname "$T")"
ROOT="$(dirname "$P")"
ENGINE="${ENGINE:-$ROOT/tools/dbt/slow32-dbt}"
DBT="${DBT:-$ROOT/tools/dbt/slow32-dbt}"
UPDATE=0
if [ "${1:-}" = --update ]; then UPDATE=1; shift; fi
# P7= given (an installed compiler, as tests/run-image.sh gives
# slow32:p7's): nothing is built
[ -n "${P7:-}" ] || bash "$P/build.sh" || exit 1
# The S/370 port feeds these sources through 80-column card images whose
# columns 73-80 are sequence numbers: no line passes column 72.
long="$(awk 'length($0) > 72 { print FILENAME ":" FNR }' "$T"/*/*.pas \
    $(ls "$T"/*/units/*.pas 2>/dev/null) \
    $(ls "$T"/*/*.seg 2>/dev/null))"
if [ -n "$long" ]; then
    echo "run-tests.sh: test lines past column 72:"; echo "$long"; exit 1
fi
# P7=: the compiler under test (default the host build; a .s32x runs on the DBT)
P7="${P7:-$P/out/p7}"
runp7() {
    case "$P7" in
        *.s32x) "$DBT" "$P7" "$@" ;;
        *) "$P7" "$@" ;;
    esac
}
DM="${DM:-$HOME/x86/dos-monster}"
TP55="${TP55:-$HOME/x86/disks/tp55}"
WORK="$(mktemp -d "${TMPDIR:-/tmp}/p7t.XXXXXX")"
trap 'rm -rf "${WORK:?}"' EXIT
pass=0; fail=0; skip=0
for src in "$T"/*/*.pas; do
    n="$(basename "${src%.pas}")"
    if [ $# -gt 0 ]; then
        hit=0; for a in "$@"; do [ "$a" = "$n" ] && hit=1; done
        [ $hit = 1 ] || continue
    fi
    d="$(dirname "$src")"
    p7src="$src"; tp=0; tp7=0; tpflag=()
    case "$d" in
        */tp|*/tperr|*/tp7)
            tp=1; tpflag=(--tp); p7src="$WORK/$n.pas"
            case "$d" in */tp7) tp7=1 ;; esac
            { printf '{$MODE TURBO}'; cat "$src"; } > "$p7src" ;;
    esac
    if [ -f "$d/$n.err" ]; then
        if [ $tp = 1 ]; then
            # through compile.sh, which finds a Turbo test's units
            : > "$WORK/$n.s"
            P7="$P7" "$P/compile.sh" --tp "$src" "$WORK/$n.s32x" > "$WORK/$n.msg" 2>&1
        else
            runp7 "$p7src" "$WORK/$n.s" > "$WORK/$n.msg" 2>&1
        fi
        if grep -qF -- "$(cat "$d/$n.err")" "$WORK/$n.msg" &&
           [ "$(tail -1 "$WORK/$n.s")" != "# p7: 0 errors" ]; then
            pass=$((pass + 1))
        else
            echo "FAIL $n: wanted the message: $(cat "$d/$n.err")"; cat "$WORK/$n.msg"
            fail=$((fail + 1))
        fi
        continue
    fi
    # a Crt test is compared as a screen, which takes python3
    if [ $tp = 1 ] && grep -qiE '^[[:space:]]*uses[^;]*crt' "$src" && ! command -v python3 >/dev/null; then
        echo "SKIP $n: a Crt screen, and no python3 to play it"
        skip=$((skip + 1)); continue
    fi
    seg=(); [ -f "$d/$n.seg" ] && seg=("$d/$n.seg")
    # a Turbo program goes through compile.sh --tp, which finds its units
    [ $tp = 1 ] && p7src="$src"
    if ! P7="$P7" "$P/compile.sh" ${tpflag[@]+"${tpflag[@]}"} "$p7src" "$WORK/$n.s32x" ${seg[@]+"${seg[@]}"} \
         > "$WORK/$n.msg" 2>&1; then
        echo "FAIL $n: does not compile"; cat "$WORK/$n.msg"
        fail=$((fail + 1)); continue
    fi
    inp=/dev/null; [ -f "$d/$n.inp" ] && inp="$d/$n.inp"
    # in $WORK, where a file a test names (reset(f, name)) is made
    (cd "$WORK" && "$ENGINE" "$WORK/$n.s32x") < "$inp" > "$WORK/$n.out" 2> "$WORK/$n.rtm"
    st=$?
    screen=0
    if [ $tp = 1 ] && grep -qiE '^[[:space:]]*uses[^;]*crt' "$src"; then
        screen=1
        python3 "$T/ansiscreen.py" < "$WORK/$n.out" > "$WORK/$n.scr"
        mv "$WORK/$n.scr" "$WORK/$n.out"
    fi
    echo "exit $st" >> "$WORK/$n.out"
    if [ $UPDATE = 1 ] && [ $tp7 = 1 ]; then
        # Borland Pascal 7's language: FPC in its TP mode
        mkdir -p "$WORK/fpc7"
        cp "$src" "$WORK/fpc7/"
        if ! grep -q 'hand-checked' "$src" &&
           (cd "$WORK/fpc7" && fpc -Mtp -Fu"$d/units" "$n.pas" > /dev/null 2>&1); then
            (cd "$WORK/fpc7" && ./"$n") < "$inp" > "$WORK/$n.fpc" 2>/dev/null
            echo "exit $?" >> "$WORK/$n.fpc"
            cp "$WORK/$n.fpc" "$d/$n.exp"
        elif [ ! -f "$d/$n.exp" ]; then
            cp "$WORK/$n.out" "$d/$n.exp"
            echo "NOTE $n: FPC cannot build it; $n.exp is p7's output -- CHECK IT BY HAND"
        fi
    elif [ $UPDATE = 1 ] && [ $tp = 1 ]; then
        # Turbo Pascal 5.5 itself; DOS wants an 8.3 name
        N="$(echo "$n" | tr a-z A-Z)"
        o="$WORK/tp-$n"; mkdir -p "$o"
        if [ -x "$DM" ] && [ -f "$TP55/TPC.EXE" ] && ! grep -q 'hand-checked' "$src"; then
            cp "$TP55/TPC.EXE" "$TP55/TURBO.TPL" "$o/"
            cp "$src" "$o/$N.PAS"
            for uf in "$d"/units/*.pas; do
                [ -f "$uf" ] || continue
                U="$(basename "$uf" .pas | tr a-z A-Z)"
                cp "$uf" "$o/$U.PAS"
            done
            # what it includes, an 8.3 name in small letters
            for uf in "$d"/*.inc; do
                [ -f "$uf" ] && cp "$uf" "$o/$(basename "$uf" | tr a-z A-Z)"
            done
            if (cd "$o" && "$DM" -V TPC.EXE /M "$N.PAS" > tpc.txt 2>&1); then
                if [ $screen = 1 ]; then
                    (cd "$o" && "$DM" -V -D screen.txt "$N.EXE") < "$inp" \
                        > /dev/null 2>&1
                    st=$?
                    cp "$o/screen.txt" "$WORK/$n.tp"
                else
                    (cd "$o" && "$DM" -V "$N.EXE") < "$inp" > "$WORK/$n.tp" 2>/dev/null
                    st=$?
                fi
                echo "exit $st" >> "$WORK/$n.tp"
                cp "$WORK/$n.tp" "$d/$n.exp"
            else
                echo "NOTE $n: Turbo Pascal 5.5 refuses it:"; tail -3 "$o/tpc.txt"
            fi
        elif [ ! -f "$d/$n.exp" ]; then
            cp "$WORK/$n.out" "$d/$n.exp"
            echo "NOTE $n: no Turbo Pascal; $n.exp is p7's output -- CHECK IT BY HAND"
        fi
    elif [ $UPDATE = 1 ]; then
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
    exp="$d/$n.exp"
    if [ $tp = 1 ] && [ -f "$exp" ]; then
        # TP gives an address, p7 a line
        rterr='s/(Runtime error [0-9]+) at [^.]*\./\1./'
        sed -E "$rterr" "$exp" > "$WORK/$n.expn"; exp="$WORK/$n.expn"
        sed -E "$rterr" "$WORK/$n.out" > "$WORK/$n.outn"
        mv "$WORK/$n.outn" "$WORK/$n.out"
    fi
    # NAME.rte: the run-time error's line and message
    if [ -f "$d/$n.rte" ] && ! cmp -s "$WORK/$n.rtm" "$d/$n.rte"; then
        echo "FAIL $n"; diff "$WORK/$n.rtm" "$d/$n.rte"
        fail=$((fail + 1))
    elif [ -f "$exp" ] && cmp -s "$WORK/$n.out" "$exp"; then
        pass=$((pass + 1))
    else
        echo "FAIL $n"; diff "$WORK/$n.out" "$exp" 2>&1 | head -20
        fail=$((fail + 1))
    fi
done
# A source line longer than p7's linemax (256) is read in pieces, and
# none can be a test file (column 72 above), so this one is made here:
# ^M split between two pieces, the M the line's last character.  TP 5.5
# refuses a line past 127 characters; the answer is hand-checked.
if [ $# -eq 0 ] || printf '%s\n' "$@" | grep -qx tpcarlong; then
    python3 - "$WORK/tpcarlong.pas" <<'PY'
import sys
pre = "  s := '"
line = pre + 'a' * (256 - len(pre) - len("' + ") - 1) + "' + ^M"
assert line.index('^') == 255 and len(line) == 257
open(sys.argv[1], 'w').write(
    "program tpcarlong;\nvar s: string;\nbegin\n" + line +
    "\n  ;\n  writeln(length(s), ' ', ord(s[length(s)]))\nend.\n")
PY
    if P7="$P7" "$P/compile.sh" --tp "$WORK/tpcarlong.pas" "$WORK/tpcarlong.s32x" \
           > "$WORK/tpcarlong.msg" 2>&1 &&
       [ "$("$ENGINE" "$WORK/tpcarlong.s32x" 2>&1)" = "244 13" ]; then
        pass=$((pass + 1))
    else
        echo "FAIL tpcarlong: ^M across a long line's pieces"; head -3 "$WORK/tpcarlong.msg"
        fail=$((fail + 1))
    fi
fi
msg="p7 tests: $pass passed, $fail failed"
[ $skip -gt 0 ] && msg="$msg, $skip skipped"
echo "$msg"
[ $fail = 0 ]
