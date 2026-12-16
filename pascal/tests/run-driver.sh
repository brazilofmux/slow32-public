#!/bin/bash
# run-driver.sh -- what compile.sh says to a command line it cannot take,
# and that it writes over no source.  No oracle; a few seconds.
set -uo pipefail
P="$(cd "$(dirname "$0")/.." && pwd)"
export P7="${P7:-$P/out/p7}"
W="$(mktemp -d "${TMPDIR:-/tmp}/p7drv.XXXXXX")"
trap 'rm -rf "${W:?}"' EXIT
cd "$W" || exit 2
echo 'program a(output); begin writeln(1) end.' > a.pas
cp a.pas b.pas
echo 'program bad(output); begin writeln(x) end.' > bad.pas
printf '{$E+}\nsegment s;\nprocedure q; begin zz := 1 end;\n.\n' > seg.pas
ok=0; bad=0
# t STATUS TEXT ARGS...: compile.sh ARGS ends with STATUS, saying TEXT
t() {
    local want="$1" text="$2" out rc; shift 2
    out="$(bash "$P/compile.sh" "$@" 2>&1)"; rc=$?
    if [ $rc = "$want" ] && [[ "$out" == *"$text"* ]]; then ok=$((ok + 1))
    else bad=$((bad + 1)); echo "FAIL compile.sh $*: status $rc, $out"; fi
}
t 2 "usage:"
t 2 "unknown option: --zork" --zork a.pas
t 2 "unknown option: -o" -o a.s32x a.pas
t 2 "no such file: none.pas" none.pas
t 2 "no such file: none.pas" a.pas a.s32x none.pas
t 2 "the output would be b.pas" a.pas b.pas
t 2 "usage:" -c a.pas a.s32o b.pas
t 2 "usage:" --heap-size
t 0 "" --heap-size 1M a.pas
t 1 "line 1: identifier not declared: x" bad.pas
t 1 "in segment seg.pas" a.pas a.s32x seg.pas
t 0 "" a.pas
cmp -s a.pas b.pas && [ -f a.s32x ] || { bad=$((bad + 1)); echo "FAIL b.pas written over, or no a.s32x"; }
echo "run-driver.sh: $ok passed, $bad failed"
[ $bad = 0 ]
