#!/bin/bash
# run-commands.sh -- the commands themselves: what sbasic, compile.sh,
# compile-bc.sh and compile-bas.sh say and exit with when a file is not
# there, a program does not load, or an output names a source.  ~5 s.
set -u
SBC="$(cd "$(dirname "$0")/.." && pwd)"
ROOT="$(dirname "$SBC")"
W="$(mktemp -d "${TMPDIR:-/tmp}/bascmd.XXXXXX")"
trap 'rm -rf "${W:?}"' EXIT
cd "$W" || exit 2
export SBC_WORK="$W/work"
n=0; bad=0
# t STATUS OUTPUT command...: its output, stdout and stderr, has OUTPUT as a line
t() {
    local st="$1" want="$2" out rc; shift 2
    out="$("$@" 2>&1 </dev/null)"; rc=$?
    n=$((n + 1))
    if [ "$rc" != "$st" ] || { [ -n "$want" ] && ! printf '%s\n' "$out" | grep -qxF -- "$want"; }; then
        bad=$((bad + 1))
        echo "FAIL: $*"; echo "  status $rc, not $st; wanted the line: $want"; printf '%s\n' "$out" | head -5 | sed 's/^/  | /'
    fi
}
sb() { "$ROOT/tools/emulator/slow32-fast" -q "$ROOT/sbasic/sbasic.s32x" "$@"; }
run() { "$ROOT/tools/emulator/slow32-fast" -q "$@"; }
piped() { printf "$1" | sb; }

printf 'PRINT "["; COMMAND$; "]"\n' > ok.bas
printf 'PRINT 1\nx = = 2\n' > syn.bas
printf 'PRINT 1\nGOTO 99\n' > undef.bas
printf "PRINT 1\n'\$INCLUDE: 'no.bi'\n" > inc.bas
printf "'\$INCLUDE: 'loop.bas'\n" > loop.bas
printf 'PRINT 1 / 0\n' > div.bas
printf '10 FOR I = 1 TO 3\n20 IF I < 3 THEN NEXT I\n30 PRINT I\n' > gw.bas
printf 'DIM a(2000000)\na(2000000) = 7\nPRINT a(2000000)\n' > big.bas
printf 'PRINT 1\n\032PRINT 2\n' > ctrlz.bas
cp ok.bas keep.bas

t 0 '[a b c]' sb ok.bas 'a b' c
t 1 'File not found: no.bas' sb no.bas
t 1 '$INCLUDE file not found: no.bi' sb inc.bas
t 1 '$INCLUDE nested too deep: loop.bas' sb loop.bas
t 1 'Error in line 1: Division by zero' sb div.bas
t 1 'Error in line 2: Label not defined' sb undef.bas
t 1 'line 2: label-undefined: label 99 is not defined' sb -check undef.bas
t 0 'check: 0 findings;' sb -check ok.bas
t 1 'line 2: label-undefined: label 99 is not defined' sb -strict undef.bas
t 0 '[]' sb -strict ok.bas
t 1 'sbasic: no option -x' sb -x
t 0 ' 1 ' sb ctrlz.bas
t 1 '' sh -c "'$ROOT/tools/emulator/slow32-fast' -q '$ROOT/sbasic/sbasic.s32x' ctrlz.bas | grep 2"
t 1 '$INCLUDE file not found: no.bi' piped "'\$INCLUDE: 'no.bi'\nPRINT 5\nRUN\n"
t 0 ' 2 ' piped 'PRINT 1 +\nRUN\nNEW\nPRINT 2\nRUN\n'
for c in compile compile-bc compile-bas; do
    C="$SBC/$c.sh"
    t 2 "$c.sh: no file no.bas" bash "$C" no.bas
    t 2 "$c.sh: keep.bas is a source, not an output" bash "$C" keep.bas keep.bas
    t 2 '' bash "$C"
    t 1 '' bash "$C" inc.bas inc.s32x
    t 1 '' bash "$C" syn.bas syn.s32x
    t 0 '' bash "$C" ok.bas ok.s32x
    t 0 '[a b c]' run ok.s32x 'a b' c
    t 0 '' bash "$C" div.bas div.s32x
    t 1 'Error in line 1: Division by zero' run div.s32x
    t 0 '' bash "$C" big.bas big.s32x
    t 1 'Error in line 1: Out of memory' run big.s32x
    t 0 '' bash "$C" --heap-size 64M big.bas big.s32x
    t 0 ' 7 ' run big.s32x
    t 2 '' bash "$C" --heap-size
    t 2 '' bash "$C" --heap-size much big.bas big.s32x
done
t 1 's32-bc: line 2: label-undefined: label 99 is not defined' bash "$SBC/compile-bc.sh" undef.bas
t 1 's32-bc: $INCLUDE file not found: no.bi' bash "$SBC/compile-bc.sh" inc.bas
t 1 's32-sbc: $INCLUDE file not found: no.bi' bash "$SBC/compile-bas.sh" inc.bas
t 1 '' bash "$SBC/compile.sh" --qb gw.bas
t 0 'compile.sh: gw.s32x by s32-sbc (SLOW BASIC)' bash "$SBC/compile.sh" gw.bas
t 0 ' 3 ' run gw.s32x
t 0 'compile.sh: gw.s32x by s32-sbc (SLOW BASIC)' bash "$SBC/compile.sh" --any --heap-size 1G gw.bas
t 0 ' 3 ' run gw.s32x
t 0 '' cmp ok.bas keep.bas
[ ! -e syn.s32x ] && [ ! -e inc.s32x ] || { bad=$((bad + 1)); echo "FAIL: a refused program left an output"; }
echo "run-commands: $((n - bad)) of $n"
[ "$bad" = 0 ]
